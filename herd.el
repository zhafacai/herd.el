;;; herd.el --- Emacs interface for GNU Shepherd services -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: zhafacai
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: unix processes tools
;; URL: https://github.com/zhafacai/herd.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A focused Emacs interface for viewing and managing GNU Shepherd services
;; via the `herd' command.  Unlike generic init-system frontends, it preserves
;; Shepherd section headings (Started, Running timers, One-shot, Stopped, etc.),
;; distinguishes timers from long-running services, runs mutations
;; asynchronously, and keeps user-level Guix Home sockets separate from sudo
;; or remote TRAMP sockets.

;;; Code:

(require 'ansi-color)
(require 'autorevert)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(defgroup herd nil
  "Emacs interface for GNU Shepherd services."
  :group 'tools
  :prefix "herd-")

(defcustom herd-program "herd"
  "Name or path of the `herd' executable."
  :type 'string
  :group 'herd)

(defcustom herd-default-socket nil
  "Default Shepherd socket path or TRAMP-prefixed spec.
When nil, omit `--socket' so `herd' uses its own default socket (typically
`$XDG_RUNTIME_DIR/shepherd/socket' for unprivileged users)."
  :type '(choice (const :tag "Default" nil)
                 (string :tag "Socket path or TRAMP spec"))
  :group 'herd)

(defcustom herd-buffer-name "*herd*"
  "Base buffer name for the default local Shepherd service list."
  :type 'string
  :group 'herd)

(defcustom herd-output-buffer-name "*herd-output*"
  "Buffer name used to record asynchronous `herd' command output."
  :type 'string
  :group 'herd)

(defcustom herd-auto-refresh-on-action t
  "When non-nil, refresh the buffer after an async action succeeds."
  :type 'boolean
  :group 'herd)

(defcustom herd-timer-poll-interval 2
  "Seconds between status polls while a triggered timer is finishing.
When nil, do not poll after triggering a timer."
  :type '(choice (const :tag "Disable polling" nil)
                 (number :tag "Seconds"))
  :group 'herd)

(defcustom herd-timer-poll-max-attempts 60
  "Maximum number of poll attempts while waiting for a timer to finish."
  :type 'integer
  :group 'herd)

(defcustom herd-timer-alarm-count 3
  "Number of upcoming timer alarms shown under each timer in `herd-list-mode'.
When nil or 0, do not display upcoming timer alarms in the list buffer."
  :type '(choice (const :tag "Hide" nil)
                 (integer :tag "Count"))
  :group 'herd)

(defcustom herd-default-log-file nil
  "Fallback log file path when `herd status' reports no per-service log file.
When nil, use `$XDG_STATE_HOME/shepherd/shepherd.log' (defaulting to
`~/.local/state/shepherd/shepherd.log') for local user instances, and
`/var/log/shepherd.log' for remote or `/var/run/' system instances."
  :type '(choice (const :tag "Auto-detect" nil)
                 (file :tag "Log file path"))
  :group 'herd)

(defcustom herd-confirm-root-actions t
  "When non-nil, ask for confirmation before stopping or restarting `root'."
  :type 'boolean
  :group 'herd)

(defface herd-state-started
  '((t :inherit success))
  "Face for started services."
  :group 'herd)

(defface herd-state-stopped
  '((t :inherit shadow))
  "Face for stopped services."
  :group 'herd)

(defface herd-state-one-shot
  '((t :inherit font-lock-constant-face))
  "Face for completed one-shot services."
  :group 'herd)

(defface herd-state-failed
  '((t :inherit error))
  "Face for failed services."
  :group 'herd)

(defface herd-state-transition
  '((t :inherit warning))
  "Face for starting or stopping services."
  :group 'herd)

(defface herd-type-timer
  '((t :inherit font-lock-type-face))
  "Face for timer services."
  :group 'herd)

(defface herd-type-one-shot
  '((t :inherit font-lock-constant-face))
  "Face for one-shot service types."
  :group 'herd)

(defface herd-type-transient
  '((t :inherit font-lock-keyword-face))
  "Face for transient service types."
  :group 'herd)

(defface herd-section
  '((t :inherit shadow))
  "Face for raw Shepherd section names."
  :group 'herd)

(defface herd-timer-alarm
  '((t :inherit shadow))
  "Face for upcoming timer alarm tree connectors and relative times."
  :group 'herd)

(defvar-local herd--socket nil
  "Shepherd socket path for the current buffer, or nil for default.")

(defvar-local herd--directory nil
  "Working directory (possibly TRAMP-prefixed) for the current buffer.")

(defvar-local herd--service nil
  "Service name associated with the current `herd-status-mode' buffer.")

(defvar-local herd--all-services nil
  "Unfiltered list of parsed service plists in the current buffer.")

(defvar-local herd--filter-type "all"
  "Active type or state filter in the current `herd-list-mode' buffer.")

(defvar-local herd--filter-regexp nil
  "Active regexp filter in the current `herd-list-mode' buffer.")

;;;; Pure parsing and helper functions

(defun herd--classify-type (section marker)
  "Derive a canonical service type string from SECTION and MARKER."
  (let ((sec (downcase section)))
    (cond
     ((string-match-p "timer" sec) "timer")
     ((or (string= marker "*")
          (string-match-p "one-shot" sec))
      "one-shot")
     ((string-match-p "transient" sec) "transient")
     (t "service"))))

(defun herd--classify-state (section marker)
  "Derive a canonical state string from SECTION and MARKER."
  (let ((sec (downcase section)))
    (cond
     ((string-match-p "fail" sec) "failed")
     ((string-match-p "starting" sec) "starting")
     ((string-match-p "stopping" sec) "stopping")
     ((string= marker "+") "started")
     ((string= marker "-") "stopped")
     ((string= marker "*") "one-shot")
     ((string= marker "!") "failed")
     ((string= marker "^") "starting")
     ((string= marker "v") "stopping")
     (t "unknown"))))

(defun herd-parse-status (output)
  "Parse `herd status' OUTPUT into a list of service plists.
Each plist has keys `:name', `:marker', `:type', `:state', and `:section'."
  (let ((clean (ansi-color-filter-apply output))
        (section "")
        services)
    (dolist (line (split-string clean "\r?\n" t))
      (cond
       ((string-match "\\`\\([^[:space:]].*\\):[[:space:]]*\\'" line)
        (setq section (string-trim (match-string 1 line))))
       ((string-match
         "\\`[[:space:]]+\\([+*!~^v-]\\)[[:space:]]+\\([^[:space:]]+\\)"
         line)
        (let* ((marker (match-string 1 line))
               (name (match-string 2 line))
               (type (herd--classify-type section marker))
               (state (herd--classify-state section marker)))
          (push (list :name name
                      :marker marker
                      :type type
                      :state state
                      :section section)
                services)))))
    (nreverse services)))

(defun herd-parse-custom-actions (output)
  "Extract custom action names from `herd status SERVICE' OUTPUT."
  (let ((lines (split-string (ansi-color-filter-apply output) "\r?\n" nil))
        (in-actions nil)
        (base-indent 0)
        actions)
    (dolist (line lines)
      (cond
       ((string-match
         "\\`\\([[:space:]]*\\)Custom actions?:[[:space:]]*\\(.*\\)\\'"
         line)
        (setq base-indent (length (match-string 1 line)))
        (let ((rest (string-trim (match-string 2 line))))
          (if (string-empty-p rest)
              (setq in-actions t)
            (setq in-actions nil)
            (dolist (act (split-string rest "[[:space:],]+" t))
              (push act actions)))))
       (in-actions
        (cond
         ((string-match-p "\\`[[:space:]]*\\'" line)
          (setq in-actions nil))
         ((and (string-match "\\`\\([[:space:]]+\\)\\([^[:space:]:]+\\)" line)
               (> (length (match-string 1 line)) base-indent))
          (push (match-string 2 line) actions))
         (t
          (setq in-actions nil))))))
    (delete-dups (nreverse actions))))

(defun herd-parse-log-file (output)
  "Extract the log file path from `herd status SERVICE' OUTPUT, or nil."
  (let ((clean (ansi-color-filter-apply output)))
    (cond
     ((string-match "Log file:[[:space:]]+\\([^[:space:]]+\\)" clean)
      (match-string 1 clean))
     ((string-match "logs to[[:space:]]+\\([^[:space:]]+\\)" clean)
      (string-trim-right (match-string 1 clean) "\\."))
     (t nil))))

(defun herd--default-log-file (socket directory)
  "Return the fallback Shepherd log file path for SOCKET and DIRECTORY."
  (cond
   (herd-default-log-file herd-default-log-file)
   ((or (and directory (file-remote-p directory))
        (and socket (string-prefix-p "/var/run/" socket)))
    "/var/log/shepherd.log")
   (t
    (expand-file-name "shepherd/shepherd.log"
                      (or (getenv "XDG_STATE_HOME")
                          "~/.local/state")))))

(defun herd-parse-recent-runs (output)
  "Extract lines under the `Recent runs:' section of `herd status' OUTPUT."
  (let ((lines (split-string (ansi-color-filter-apply output) "\r?\n" nil))
        (in-runs nil)
        runs)
    (dolist (line lines)
      (cond
       ((string-match-p "\\`Recent runs:[[:space:]]*\\'" line)
        (setq in-runs t))
       (in-runs
        (if (string-match-p "\\`[[:space:]]+[^[:space:]]" line)
            (push (string-trim line) runs)
          (setq in-runs nil)))))
    (nreverse runs)))

(defun herd-parse-upcoming-alarms (output)
  "Extract lines under `Upcoming timer alarms:' in `herd status' OUTPUT."
  (let ((lines (split-string (ansi-color-filter-apply output) "\r?\n" nil))
        (in-alarms nil)
        alarms)
    (dolist (line lines)
      (cond
       ((string-match-p "\\`Upcoming timer alarms:[[:space:]]*\\'" line)
        (setq in-alarms t))
       (in-alarms
        (if (string-match-p "\\`[[:space:]]+[^[:space:]]" line)
            (push (string-trim line) alarms)
          (setq in-alarms nil)))))
    (nreverse alarms)))

(defun herd-timer-running-p (output)
  "Return non-nil if `herd status' OUTPUT indicates a timer is running now."
  (let ((clean (ansi-color-filter-apply output)))
    (and (string-match-p "Timed service\\." clean)
         (not (string-match-p "Awaiting next timer alarm" clean))
         (string-match-p
          "\\(?:Running\\|Executing\\|Currently running\\|Process .+ running\\)"
          clean))))

(defun herd--matches-filter-p (service &optional type-filter regexp)
  "Return non-nil if SERVICE plist matches TYPE-FILTER and REGEXP."
  (let ((name (plist-get service :name))
        (type (plist-get service :type))
        (state (plist-get service :state))
        (section (plist-get service :section)))
    (and (or (null type-filter)
             (string= type-filter "all")
             (string= type type-filter)
             (string= state type-filter))
         (or (null regexp)
             (string-empty-p regexp)
             (string-match-p regexp name)
             (string-match-p regexp type)
             (string-match-p regexp state)
             (string-match-p regexp section)))))

(defun herd--split-socket-spec (spec)
  "Split socket SPEC into a cons cell (DIRECTORY . SOCKET-PATH).
When SPEC is nil or empty, return (HOME . nil).
When SPEC has a TRAMP prefix such as \"/sudo::/var/run/shepherd/socket\",
return (\"/sudo::/\" . \"/var/run/shepherd/socket\")."
  (let ((home (expand-file-name "~/")))
    (if (or (null spec) (string-empty-p spec))
        (cons home nil)
      (if-let* ((remote (file-remote-p spec)))
          (let* ((local (file-remote-p spec 'localname))
                 (has-local (and local
                                 (not (string-empty-p local))
                                 (not (string= local "/"))))
                 (prefix (if (and has-local (string-suffix-p local spec))
                             (substring spec 0 (- (length spec) (length local)))
                           spec))
                 (dir (concat (string-trim-right prefix "/") "/")))
            (cons (if (file-remote-p dir) dir (concat remote "/"))
                  (and has-local local)))
        (cons home spec)))))

(defun herd--build-args (socket args)
  "Return CLI argument list for `herd' with optional SOCKET and ARGS."
  (if (and socket (not (string-empty-p socket)))
      (cons (concat "--socket=" socket) args)
    args))

(defun herd--buffer-name (socket directory)
  "Return a descriptive buffer name for SOCKET and DIRECTORY."
  (let ((remote (and directory
                     (when-let* ((r (file-remote-p directory)))
                       (substring-no-properties r)))))
    (cond
     ((and remote socket) (format "*herd: %s%s*" remote socket))
     (remote (format "*herd: %s*" remote))
     (socket (format "*herd: %s*" socket))
     (t herd-buffer-name))))

(defun herd--state-face (state)
  "Return the face corresponding to service STATE."
  (pcase state
    ("started" 'herd-state-started)
    ("stopped" 'herd-state-stopped)
    ("one-shot" 'herd-state-one-shot)
    ("failed" 'herd-state-failed)
    ((or "starting" "stopping") 'herd-state-transition)
    (_ 'default)))

(defun herd--type-face (type)
  "Return the face corresponding to service TYPE."
  (pcase type
    ("timer" 'herd-type-timer)
    ("one-shot" 'herd-type-one-shot)
    ("transient" 'herd-type-transient)
    (_ 'default)))

(defun herd--format-entry (service)
  "Convert parsed SERVICE plist into a `tabulated-list-entries' element."
  (let ((name (plist-get service :name))
        (type (plist-get service :type))
        (state (plist-get service :state))
        (section (plist-get service :section)))
    (list name
          (vector
           name
           (propertize type 'face (herd--type-face type))
           (propertize state 'face (herd--state-face state))
           (propertize section 'face 'herd-section)))))

;;;; Process execution

(defun herd--run-sync (args &optional socket directory)
  "Run `herd' synchronously with ARGS, optional SOCKET, and DIRECTORY.
Return stdout on exit status 0; otherwise signal an error."
  (let* ((pair (herd--split-socket-spec socket))
         (default-directory (or directory (car pair)))
         (cmd-args (herd--build-args (cdr pair) args)))
    (with-temp-buffer
      (let ((exit (apply #'process-file herd-program nil t nil cmd-args)))
        (if (equal exit 0)
            (buffer-string)
          (error "%s %s failed (exit %s): %s"
                 herd-program
                 (string-join cmd-args " ")
                 exit
                 (string-trim (buffer-string))))))))

(defun herd--run-async (action service &optional extra-args)
  "Run `herd ACTION SERVICE [EXTRA-ARGS...]' asynchronously."
  (let* ((default-directory (or herd--directory (expand-file-name "~/")))
         (cmd-args (herd--build-args herd--socket
                                     (append (list action service) extra-args)))
         (origin-buf (current-buffer))
         (out-buf (get-buffer-create herd-output-buffer-name))
         (proc-name (format "herd-%s-%s" action service)))
    (with-current-buffer out-buf
      (unless (derived-mode-p 'special-mode)
        (special-mode))
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (unless (bobp) (insert "\n"))
        (insert (format "=== %s %s ===\n"
                        herd-program (string-join cmd-args " "))))
      (goto-char (point-max)))
    (let ((proc (apply #'start-file-process
                       proc-name out-buf herd-program cmd-args)))
      (with-current-buffer out-buf
        (set-marker (process-mark proc) (point-max)))
      (set-process-filter
       proc
       (lambda (p chunk)
         (when-let* ((buf (process-buffer p)))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (let ((inhibit-read-only t)
                     (moving (= (point) (process-mark p))))
                 (save-excursion
                   (goto-char (process-mark p))
                   (insert (ansi-color-filter-apply chunk))
                   (set-marker (process-mark p) (point)))
                 (when moving
                   (goto-char (process-mark p)))))))))
      (set-process-sentinel
       proc
       (lambda (p _event)
         (when (memq (process-status p) '(exit signal))
           (let ((code (process-exit-status p)))
             (if (and (eq (process-status p) 'exit) (zerop code))
                 (progn
                   (message "herd %s %s: ok" action service)
                   (when (and herd-auto-refresh-on-action
                              (buffer-live-p origin-buf))
                     (with-current-buffer origin-buf
                       (when (derived-mode-p 'herd-list-mode 'herd-status-mode)
                         (let ((baseline
                                (and (string= action "trigger")
                                     (derived-mode-p 'herd-status-mode)
                                     (herd-parse-recent-runs
                                      (buffer-substring-no-properties
                                       (point-min) (point-max))))))
                           (when (and (string= action "trigger")
                                      herd-timer-poll-interval)
                             (herd--begin-timer-poll service baseline))
                           (revert-buffer nil t))))))
               (when (buffer-live-p out-buf)
                 (display-buffer out-buf))
               (message "herd %s %s failed (exit %d)"
                        action service code)))))))))

;;;; Buffer state and UI helpers

(defun herd--current-service ()
  "Return the service name for the current buffer or point."
  (cond
   ((derived-mode-p 'herd-status-mode)
    (or herd--service (user-error "No service associated with this buffer")))
   ((derived-mode-p 'herd-list-mode)
    (or (tabulated-list-get-id) (user-error "No service at point")))
   (t
    (user-error "Not in a herd buffer"))))

(defun herd--confirm-if-root (action service)
  "Confirm potentially disruptive ACTION on the `root' SERVICE."
  (when (and herd-confirm-root-actions
             (string= service "root")
             (not (yes-or-no-p
                   (format "Really %s `%s' (affects all services)? "
                           action service))))
    (user-error "Aborted")))

(defun herd--read-socket ()
  "Prompt for a Shepherd socket spec, or nil for the default socket."
  (let* ((xdg (getenv "XDG_RUNTIME_DIR"))
         (candidates
          (delq nil
                (list ""
                      (and xdg (expand-file-name "shepherd/socket" xdg))
                      "/var/run/shepherd/socket"
                      "/sudo::/var/run/shepherd/socket")))
         (choice (completing-read
                  "Shepherd socket (empty for default): "
                  candidates nil nil)))
    (if (string-empty-p choice) nil choice)))

(defun herd--update-mode-line ()
  "Update `mode-line-process' with socket and active filter info."
  (let ((parts nil)
        (remote (and herd--directory
                     (when-let* ((r (file-remote-p herd--directory)))
                       (substring-no-properties r)))))
    (when remote (push remote parts))
    (when herd--socket (push herd--socket parts))
    (when (and herd--filter-type (not (string= herd--filter-type "all")))
      (push (format "type:%s" herd--filter-type) parts))
    (when (and herd--filter-regexp (not (string-empty-p herd--filter-regexp)))
      (push (format "/%s/" herd--filter-regexp) parts))
    (setq mode-line-process
          (if parts
              (format " [%s]" (string-join (nreverse parts) " "))
            ""))))

(defun herd--apply-filters ()
  "Recompute displayed entries from cached services and active filters."
  (let ((filtered (seq-filter
                   (lambda (svc)
                     (herd--matches-filter-p
                      svc herd--filter-type herd--filter-regexp))
                   herd--all-services)))
    (setq tabulated-list-entries (mapcar #'herd--format-entry filtered))
    (herd--update-mode-line)
    (tabulated-list-print t)
    (herd--apply-alarm-overlays)))

(defvar-local herd--timer-alarms nil
  "Hash table mapping timer service names to lists of upcoming alarm strings.")

(defvar-local herd--alarm-processes nil
  "Active processes fetching upcoming alarms in `herd-list-mode'.")

(defun herd--format-alarm-line (prefix alarm)
  "Format a single ALARM line with tree PREFIX."
  (let* ((tree (propertize (concat "    " prefix " ") 'face 'herd-timer-alarm))
         (body (if (string-match "\\`\\(.+?\\)[[:space:]]+\\(([^)]+)\\)\\'" alarm)
                   (concat (propertize (match-string 1 alarm)
                                       'face 'herd-type-timer)
                           " "
                           (propertize (match-string 2 alarm)
                                       'face 'herd-timer-alarm))
                 (propertize alarm 'face 'herd-type-timer))))
    (concat "\n" tree body)))

(defun herd--format-timer-alarms (alarms)
  "Format ALARMS list as a tree `after-string' for a timer row."
  (let* ((limit (if (and (integerp herd-timer-alarm-count)
                         (> herd-timer-alarm-count 0))
                    herd-timer-alarm-count
                  0))
         (shown (seq-take alarms limit))
         (count (length shown))
         (idx 0)
         parts)
    (dolist (alarm shown)
      (setq idx (1+ idx))
      (push (herd--format-alarm-line
             (if (= idx count) "└─" "├─")
             alarm)
            parts))
    (apply #'concat (nreverse parts))))

(defun herd--clear-alarm-overlays ()
  "Remove all upcoming timer alarm overlays in the current buffer."
  (remove-overlays (point-min) (point-max) 'herd-timer-alarm t))

(defun herd--apply-alarm-overlays ()
  "Apply cached upcoming timer alarm overlays to visible rows."
  (herd--clear-alarm-overlays)
  (when (and (hash-table-p herd--timer-alarms)
             (integerp herd-timer-alarm-count)
             (> herd-timer-alarm-count 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((id (tabulated-list-get-id))
               (alarms (and id (gethash id herd--timer-alarms))))
          (when alarms
            (let* ((eol (line-end-position))
                   (ov (make-overlay eol eol)))
              (overlay-put ov 'herd-timer-alarm t)
              (overlay-put ov 'after-string
                           (herd--format-timer-alarms alarms)))))
        (forward-line 1)))))

(defun herd--kill-alarm-processes ()
  "Stop all in-flight timer alarm fetch processes in the current buffer."
  (dolist (proc herd--alarm-processes)
    (when (process-live-p proc)
      (delete-process proc)))
  (setq herd--alarm-processes nil))

(defun herd--fetch-timer-alarms ()
  "Asynchronously fetch upcoming alarms for active timers in the list buffer."
  (herd--kill-alarm-processes)
  (if (not (and (integerp herd-timer-alarm-count)
                (> herd-timer-alarm-count 0)))
      (progn
        (when (hash-table-p herd--timer-alarms)
          (clrhash herd--timer-alarms))
        (herd--clear-alarm-overlays))
    (unless (hash-table-p herd--timer-alarms)
      (setq herd--timer-alarms (make-hash-table :test #'equal)))
    (let ((buf (current-buffer))
          (default-directory (or herd--directory (expand-file-name "~/")))
          (active-timers (seq-filter
                          (lambda (svc)
                            (and (string= (plist-get svc :type) "timer")
                                 (not (string= (plist-get svc :state) "stopped"))))
                          herd--all-services)))
      ;; Drop stale entries for services no longer active timers.
      (let ((keep (mapcar (lambda (s) (plist-get s :name)) active-timers)))
        (maphash (lambda (k _v)
                   (unless (member k keep)
                     (remhash k herd--timer-alarms)))
                 herd--timer-alarms))
      (dolist (svc active-timers)
        (let* ((name (plist-get svc :name))
               (cmd-args (herd--build-args herd--socket (list "status" name)))
               (tmp-buf (generate-new-buffer " *herd-alarm-tmp*")))
          (let ((proc (condition-case nil
                          (apply #'start-file-process
                                 (format "herd-alarm-%s" name)
                                 tmp-buf herd-program cmd-args)
                        (error
                         (when (buffer-live-p tmp-buf)
                           (kill-buffer tmp-buf))
                         nil))))
            (when proc
              (push proc herd--alarm-processes)
              (set-process-query-on-exit-flag proc nil)
              (set-process-sentinel
               proc
               (lambda (p _event)
                 (when (memq (process-status p) '(exit signal))
                   (unwind-protect
                       (when (buffer-live-p buf)
                         (let ((raw (if (buffer-live-p tmp-buf)
                                        (with-current-buffer tmp-buf
                                          (buffer-string))
                                      "")))
                           (with-current-buffer buf
                             (when (memq p herd--alarm-processes)
                               (setq herd--alarm-processes
                                     (delq p herd--alarm-processes))
                               (when (and (eq (process-status p) 'exit)
                                          (zerop (process-exit-status p))
                                          (hash-table-p herd--timer-alarms))
                                 (let ((alarms (herd-parse-upcoming-alarms raw)))
                                   (if alarms
                                       (puthash name alarms herd--timer-alarms)
                                     (remhash name herd--timer-alarms))
                                   (herd--apply-alarm-overlays)))))))
                     (when (buffer-live-p tmp-buf)
                       (kill-buffer tmp-buf)))))))))))))

(defun herd--list-revert (&optional ignore-auto noconfirm)
  "Refresh `herd-list-mode' entries and asynchronously load timer alarms."
  (tabulated-list-revert ignore-auto noconfirm)
  (herd--apply-alarm-overlays)
  (herd--fetch-timer-alarms))

(defun herd--list-cleanup ()
  "Cancel background timers and alarm fetch processes in `herd-list-mode'."
  (herd--cancel-poll-timer)
  (herd--kill-alarm-processes))

(defun herd--refresh ()
  "Fetch current Shepherd services and populate `tabulated-list-entries'."
  (let* ((raw (herd--run-sync '("status") herd--socket herd--directory))
         (services (herd-parse-status raw))
         (filtered (seq-filter
                    (lambda (svc)
                      (herd--matches-filter-p
                       svc herd--filter-type herd--filter-regexp))
                    services)))
    (setq herd--all-services services)
    (setq tabulated-list-entries (mapcar #'herd--format-entry filtered))
    (herd--update-mode-line)
    (when (null filtered)
      (if (null services)
          (message "No Shepherd services found")
        (message "No Shepherd services match current filter")))))

(defvar-local herd--status-process nil
  "Active process refreshing the current `herd-status-mode' buffer.")

(defvar-local herd--poll-timer nil
  "Active timer polling a running Shepherd timed service.")

(defvar-local herd--poll-service nil
  "Service name currently being polled for completion.")

(defvar-local herd--poll-baseline nil
  "Baseline `Recent runs:' lines captured before a triggered timer completes.")

(defvar-local herd--poll-attempts 0
  "Number of poll ticks already executed for `herd--poll-service'.")

(defun herd--cancel-poll-timer ()
  "Cancel any active timer-completion poll in the current buffer."
  (when (timerp herd--poll-timer)
    (cancel-timer herd--poll-timer))
  (setq herd--poll-timer nil
        herd--poll-service nil
        herd--poll-baseline nil
        herd--poll-attempts 0))

(defun herd--poll-tick (buf)
  "Perform one timer-completion poll tick for buffer BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq herd--poll-timer nil)
      (cond
       ((not herd--poll-service) nil)
       ((derived-mode-p 'herd-status-mode)
        (revert-buffer nil t))
       ((derived-mode-p 'herd-list-mode)
        (let* ((svc herd--poll-service)
               (default-directory (or herd--directory (expand-file-name "~/")))
               (cmd-args (herd--build-args herd--socket (list "status" svc)))
               (tmp-buf (generate-new-buffer " *herd-poll-tmp*")))
          (let ((proc (condition-case nil
                          (apply #'start-file-process
                                 (format "herd-poll-%s" svc)
                                 tmp-buf herd-program cmd-args)
                        (error
                         (when (buffer-live-p tmp-buf)
                           (kill-buffer tmp-buf))
                         nil))))
            (if (not proc)
                (herd--cancel-poll-timer)
              (set-process-query-on-exit-flag proc nil)
              (set-process-sentinel
               proc
               (lambda (p _event)
                 (when (memq (process-status p) '(exit signal))
                   (unwind-protect
                       (when (buffer-live-p buf)
                         (let ((raw (if (buffer-live-p tmp-buf)
                                        (with-current-buffer tmp-buf
                                          (buffer-string))
                                      "")))
                           (with-current-buffer buf
                             (when (and herd--poll-service
                                        (string= herd--poll-service svc))
                               (if (and (eq (process-status p) 'exit)
                                        (zerop (process-exit-status p)))
                                   (herd--handle-poll-output svc raw t)
                                 (herd--cancel-poll-timer))))))
                     (when (buffer-live-p tmp-buf)
                       (kill-buffer tmp-buf))))))))))))))

(defun herd--schedule-poll ()
  "Schedule the next poll tick in the current buffer if allowed."
  (when (timerp herd--poll-timer)
    (cancel-timer herd--poll-timer)
    (setq herd--poll-timer nil))
  (when (and herd-timer-poll-interval
             herd--poll-service
             (< herd--poll-attempts herd-timer-poll-max-attempts))
    (setq herd--poll-attempts (1+ herd--poll-attempts))
    (setq herd--poll-timer
          (run-at-time herd-timer-poll-interval nil
                       #'herd--poll-tick (current-buffer)))))

(defun herd--begin-timer-poll (service &optional baseline)
  "Begin polling SERVICE for timer completion in the current buffer.
BASELINE is the list of `Recent runs:' lines recorded prior to the run."
  (herd--cancel-poll-timer)
  (when herd-timer-poll-interval
    (setq herd--poll-service service
          herd--poll-baseline baseline
          herd--poll-attempts 0)
    (herd--schedule-poll)))

(defun herd--handle-poll-output (service raw &optional revert-list)
  "Evaluate `herd status' RAW output for polled timer SERVICE.
When REVERT-LIST is non-nil, revert the current `herd-list-mode' buffer
once the timer run finishes."
  (let* ((clean (ansi-color-filter-apply (replace-regexp-in-string "\r" "" raw)))
         (running (herd-timer-running-p clean))
         (runs (herd-parse-recent-runs clean))
         (runs-changed (and herd--poll-baseline
                            (not (equal runs herd--poll-baseline))))
         (grace-expired (>= herd--poll-attempts 3)))
    (cond
     ((and running (< herd--poll-attempts herd-timer-poll-max-attempts))
      (herd--schedule-poll))
     ((and (not running) (or runs-changed grace-expired))
      (herd--cancel-poll-timer)
      (when (and revert-list (derived-mode-p 'herd-list-mode))
        (revert-buffer nil t))
      (message "herd timer %s finished" service))
     ((< herd--poll-attempts herd-timer-poll-max-attempts)
      (unless herd--poll-baseline
        (setq herd--poll-baseline runs))
      (herd--schedule-poll))
     (t
      (herd--cancel-poll-timer)))))

(defun herd--status-kill-process ()
  "Stop any in-flight refresh process and poll timer in the current buffer."
  (when (process-live-p herd--status-process)
    (delete-process herd--status-process))
  (setq herd--status-process nil)
  (herd--cancel-poll-timer))

(defun herd--status-revert (&optional _ignore-auto _noconfirm)
  "Refresh the current `herd-status-mode' buffer with native ANSI colors."
  (let* ((svc (or herd--service
                  (user-error "No service associated with this buffer")))
         (status-buf (current-buffer))
         (default-directory (or herd--directory (expand-file-name "~/")))
         (cmd-args (herd--build-args herd--socket (list "status" svc)))
         (tmp-buf (generate-new-buffer " *herd-status-tmp*"))
         (process-connection-type t)
         (process-environment
          (cons "TERM=xterm-256color"
                (seq-remove (lambda (entry)
                              (string-prefix-p "TERM=" entry))
                            process-environment))))
    (when (process-live-p herd--status-process)
      (delete-process herd--status-process))
    (setq herd--status-process nil)
    (let ((proc (condition-case err
                    (apply #'start-file-process
                           (format "herd-status-%s" svc)
                           tmp-buf
                           herd-program
                           cmd-args)
                  (error
                   (when (buffer-live-p tmp-buf)
                     (kill-buffer tmp-buf))
                   (signal (car err) (cdr err))))))
      (setq herd--status-process proc)
      (set-process-coding-system proc 'utf-8-unix 'utf-8-unix)
      (set-process-query-on-exit-flag proc nil)
      (set-process-sentinel
       proc
       (lambda (p _event)
         (when (memq (process-status p) '(exit signal))
           (unwind-protect
               (when (and (buffer-live-p status-buf)
                          (eq (buffer-local-value 'herd--status-process status-buf) p))
                 (let ((code (process-exit-status p))
                       (raw (if (buffer-live-p tmp-buf)
                                (with-current-buffer tmp-buf
                                  (buffer-string))
                              "")))
                   (with-current-buffer status-buf
                     (setq herd--status-process nil)
                     (if (and (eq (process-status p) 'exit) (zerop code))
                         (let ((inhibit-read-only t)
                               (pos (point)))
                           (remove-overlays (point-min) (point-max))
                           (erase-buffer)
                           (insert (replace-regexp-in-string "\r" "" raw))
                           (let ((ansi-color-apply-face-function
                                  #'ansi-color-apply-overlay-face))
                             (ansi-color-apply-on-region (point-min) (point-max)))
                           (goto-char (min pos (point-max)))
                           (cond
                            (herd--poll-service
                             (herd--handle-poll-output svc raw))
                            ((and herd-timer-poll-interval
                                  (herd-timer-running-p raw))
                             (herd--begin-timer-poll
                              svc (herd-parse-recent-runs raw)))))
                       (herd--cancel-poll-timer)
                       (message "herd status %s failed (exit %d): %s"
                                svc code
                                (string-trim
                                 (ansi-color-filter-apply
                                  (replace-regexp-in-string "\r" "" raw))))))))
             (when (buffer-live-p tmp-buf)
               (kill-buffer tmp-buf)))))))))

;;;; Interactive commands

(defun herd-start (service)
  "Start Shepherd SERVICE."
  (interactive (list (herd--current-service)))
  (herd--run-async "start" service))

(defun herd-stop (service)
  "Stop Shepherd SERVICE."
  (interactive (list (herd--current-service)))
  (herd--confirm-if-root "stop" service)
  (herd--run-async "stop" service))

(defun herd-restart (service)
  "Restart Shepherd SERVICE."
  (interactive (list (herd--current-service)))
  (herd--confirm-if-root "restart" service)
  (herd--run-async "restart" service))

(defun herd-enable (service)
  "Enable Shepherd SERVICE."
  (interactive (list (herd--current-service)))
  (herd--run-async "enable" service))

(defun herd-disable (service)
  "Disable Shepherd SERVICE."
  (interactive (list (herd--current-service)))
  (herd--run-async "disable" service))

(defun herd-trigger (service)
  "Trigger Shepherd timer SERVICE immediately."
  (interactive (list (herd--current-service)))
  (herd--run-async "trigger" service))

(defun herd-run-action (service action)
  "Run a custom Shepherd ACTION on SERVICE."
  (interactive
   (let* ((svc (herd--current-service))
          (status (condition-case nil
                      (herd--run-sync (list "status" svc)
                                      herd--socket herd--directory)
                    (error "")))
          (detected (herd-parse-custom-actions status))
          (candidates (delete-dups
                       (append detected
                               '("trigger" "reload" "schedule"
                                 "pause" "resume" "configuration"))))
          (act (completing-read
                (format "Action for %s: " svc)
                candidates nil nil)))
     (when (string-empty-p act)
       (user-error "Action cannot be empty"))
     (list svc act)))
  (herd--run-async action service))

(defun herd-status (service)
  "Display detailed `herd status' output for SERVICE."
  (interactive (list (herd--current-service)))
  (let ((socket herd--socket)
        (dir herd--directory)
        (buf (get-buffer-create (format "*herd-status: %s*" service))))
    (with-current-buffer buf
      (unless (derived-mode-p 'herd-status-mode)
        (herd-status-mode))
      (setq herd--service service
            herd--socket socket
            herd--directory dir)
      (revert-buffer nil t))
    (pop-to-buffer buf)))

(defun herd-doc (service)
  "Display `herd doc' documentation for SERVICE."
  (interactive (list (herd--current-service)))
  (let ((output (herd--run-sync (list "doc" service)
                                herd--socket herd--directory))
        (buf (get-buffer-create (format "*herd-doc: %s*" service))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (ansi-color-filter-apply output))
        (goto-char (point-min)))
      (special-mode))
    (pop-to-buffer buf)))

(defun herd-view-log (service)
  "Open the log file reported by `herd status' for SERVICE.
If no per-service log file is reported, fall back to Shepherd's main log
file (see `herd-default-log-file')."
  (interactive (list (herd--current-service)))
  (let* ((dir herd--directory)
         (status (herd--run-sync (list "status" service) herd--socket dir))
         (reported (herd-parse-log-file status))
         (log-file (or reported (herd--default-log-file herd--socket dir)))
         (remote (and dir (file-remote-p dir)))
         (target (if (and remote (not (file-remote-p log-file)))
                     (concat remote log-file)
                   log-file)))
    (unless reported
      (message "No per-service log file for `%s'; opening %s" service target))
    (unless (file-readable-p target)
      (user-error "Log file is not readable: %s" target))
    (let ((buf (find-file-other-window target)))
      (with-current-buffer buf
        (read-only-mode 1)
        (auto-revert-tail-mode 1)
        (goto-char (point-max))))))

(defun herd-filter (regexp)
  "Filter displayed services by REGEXP (empty string clears the filter)."
  (interactive
   (list (read-string "Filter regexp (empty to clear): "
                      herd--filter-regexp 'regexp-history)))
  (setq herd--filter-regexp (if (string-empty-p regexp) nil regexp))
  (herd--apply-filters))

(defun herd-filter-type (type)
  "Filter displayed services by TYPE or state."
  (interactive
   (list (completing-read
          "Filter (type or state): "
          '("all" "service" "timer" "one-shot" "transient"
            "started" "stopped" "failed" "starting" "stopping")
          nil t nil nil "all")))
  (setq herd--filter-type type)
  (herd--apply-filters))

(defun herd-clear-filter ()
  "Clear all active filters in the current `herd-list-mode' buffer."
  (interactive)
  (setq herd--filter-type "all"
        herd--filter-regexp nil)
  (herd--apply-filters))

(defun herd-select-socket (socket)
  "Switch the current `herd-list-mode' buffer to SOCKET and refresh."
  (interactive (list (herd--read-socket)))
  (unless (derived-mode-p 'herd-list-mode)
    (user-error "Not in a herd list buffer"))
  (let* ((pair (herd--split-socket-spec socket))
         (dir (car pair))
         (sock (cdr pair)))
    (setq herd--socket sock
          herd--directory dir)
    (rename-buffer (herd--buffer-name sock dir) t)
    (herd--update-mode-line)
    (revert-buffer nil t)))

;;;; Keymaps and major modes

(defvar-keymap herd-list-mode-map
  :doc "Keymap for `herd-list-mode'."
  :parent tabulated-list-mode-map
  "RET" #'herd-status
  "s"   #'herd-start
  "k"   #'herd-stop
  "r"   #'herd-restart
  "e"   #'herd-enable
  "d"   #'herd-disable
  "t"   #'herd-trigger
  "a"   #'herd-run-action
  "l"   #'herd-view-log
  "D"   #'herd-doc
  "/"   #'herd-filter
  "f"   #'herd-filter-type
  "c"   #'herd-clear-filter
  "@"   #'herd-select-socket)

(defvar-keymap herd-status-mode-map
  :doc "Keymap for `herd-status-mode'."
  :parent special-mode-map
  "s" #'herd-start
  "k" #'herd-stop
  "r" #'herd-restart
  "e" #'herd-enable
  "d" #'herd-disable
  "t" #'herd-trigger
  "a" #'herd-run-action
  "l" #'herd-view-log
  "D" #'herd-doc)

(define-derived-mode herd-list-mode tabulated-list-mode "Herd"
  "Major mode for viewing and managing GNU Shepherd services.

\\{herd-list-mode-map}"
  (setq tabulated-list-format [("Service" 28 t)
                               ("Type"    10 t)
                               ("State"   10 t)
                               ("Section" 20 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (setq herd--filter-type "all"
        herd--filter-regexp nil
        herd--all-services nil
        herd--timer-alarms (make-hash-table :test #'equal)
        herd--alarm-processes nil)
  (add-hook 'tabulated-list-revert-hook #'herd--refresh nil t)
  (setq-local line-move-visual nil)
  (setq-local revert-buffer-function #'herd--list-revert)
  (add-hook 'kill-buffer-hook #'herd--list-cleanup nil t)
  (tabulated-list-init-header))

(define-derived-mode herd-status-mode special-mode "Herd-Status"
  "Major mode for inspecting a single GNU Shepherd service.

\\{herd-status-mode-map}"
  (setq-local revert-buffer-function #'herd--status-revert)
  (add-hook 'kill-buffer-hook #'herd--status-kill-process nil t))


;;;; Entry point

;;;###autoload
(defun herd (&optional socket)
  "Open the GNU Shepherd services buffer.
With prefix argument, prompt for SOCKET (may include a TRAMP prefix such
as \"/sudo::/var/run/shepherd/socket\")."
  (interactive
   (list (if current-prefix-arg (herd--read-socket) herd-default-socket)))
  (let* ((pair (herd--split-socket-spec socket))
         (dir (car pair))
         (sock (cdr pair))
         (buf (get-buffer-create (herd--buffer-name sock dir))))
    (with-current-buffer buf
      (unless (derived-mode-p 'herd-list-mode)
        (herd-list-mode))
      (setq herd--socket sock
            herd--directory dir)
      (herd--update-mode-line)
      (revert-buffer nil t))
    (pop-to-buffer buf)))

(provide 'herd)
;;; herd.el ends here
