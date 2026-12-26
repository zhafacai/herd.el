;;; herd-test.el --- Tests for herd -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT unit tests for `herd.el'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'herd)

(defconst herd-test--sample-home-status
  "\
Started:
 + root
Running timers:
 + mbsync-gmail
 + update-config
 + update-system
One-shot:
 * home-sops-secret-data
 * home-sops-secrets
"
  "Sample `herd status' output from a Guix Home user instance.")

(ert-deftest herd-test-parse-status-user-home ()
  "Distinguish services, timers, and one-shot entries from `herd status'."
  (let ((parsed (herd-parse-status herd-test--sample-home-status)))
    (should (= (length parsed) 6))
    (should (equal (nth 0 parsed)
                   '(:name "root" :marker "+" :type "service"
                           :state "started" :section "Started")))
    (should (equal (nth 1 parsed)
                   '(:name "mbsync-gmail" :marker "+" :type "timer"
                           :state "started" :section "Running timers")))
    (should (equal (nth 2 parsed)
                   '(:name "update-config" :marker "+" :type "timer"
                           :state "started" :section "Running timers")))
    (should (equal (nth 3 parsed)
                   '(:name "update-system" :marker "+" :type "timer"
                           :state "started" :section "Running timers")))
    (should (equal (nth 4 parsed)
                   '(:name "home-sops-secret-data" :marker "*" :type "one-shot"
                           :state "one-shot" :section "One-shot")))
    (should (equal (nth 5 parsed)
                   '(:name "home-sops-secrets" :marker "*" :type "one-shot"
                           :state "one-shot" :section "One-shot")))))

(ert-deftest herd-test-parse-status-all-sections ()
  "Handle stopped, failed, transitioning, transient, and stopped timers."
  (let* ((raw "\
Stopped:
 - ssh-daemon
Failed to start:
 ! broken-svc
Starting:
 ^ slow-svc
Stopping:
 v closing-svc
Running transient services:
 + tmp-job
Stopped timers:
 - old-timer
")
         (parsed (herd-parse-status raw)))
    (should (= (length parsed) 6))
    (should (equal (plist-get (nth 0 parsed) :state) "stopped"))
    (should (equal (plist-get (nth 0 parsed) :type) "service"))
    (should (equal (plist-get (nth 1 parsed) :state) "failed"))
    (should (equal (plist-get (nth 2 parsed) :state) "starting"))
    (should (equal (plist-get (nth 3 parsed) :state) "stopping"))
    (should (equal (plist-get (nth 4 parsed) :type) "transient"))
    (should (equal (plist-get (nth 4 parsed) :state) "started"))
    (should (equal (plist-get (nth 5 parsed) :type) "timer"))
    (should (equal (plist-get (nth 5 parsed) :state) "stopped"))))

(ert-deftest herd-test-parse-status-no-headers ()
  "Parse legacy `herd status' lines without section headers."
  (let ((parsed (herd-parse-status " + root\n - foo\n * bar\n")))
    (should (equal parsed
                   '((:name "root" :marker "+" :type "service"
                            :state "started" :section "")
                     (:name "foo" :marker "-" :type "service"
                            :state "stopped" :section "")
                     (:name "bar" :marker "*" :type "one-shot"
                            :state "one-shot" :section ""))))))

(ert-deftest herd-test-parse-status-ansi-and-crlf ()
  "Strip ANSI color escapes and CRLF endings before parsing."
  (let* ((raw "\e[1mRunning timers:\e[0m\r\n \e[32m+\e[0m mbsync-gmail\r\n")
         (parsed (herd-parse-status raw)))
    (should (equal parsed
                   '((:name "mbsync-gmail" :marker "+" :type "timer"
                            :state "started" :section "Running timers"))))))

(ert-deftest herd-test-parse-status-empty-and-noise ()
  "Return nil on empty output or non-service messages."
  (should (null (herd-parse-status "")))
  (should (null (herd-parse-status "herd: error: connection refused\n"))))

(ert-deftest herd-test-parse-custom-actions-inline ()
  "Parse comma- or space-separated inline custom actions."
  (let ((raw "? mbsync-gmail\n  Custom actions: trigger, reload\n  Log file: /tmp/a.log\n"))
    (should (equal (herd-parse-custom-actions raw) '("trigger" "reload")))))

(ert-deftest herd-test-parse-custom-actions-multiline ()
  "Parse indented multiline custom actions."
  (let ((raw "\
? web
  Custom actions:
    reload
    rotate-logs
  Log file: /var/log/web.log
"))
    (should (equal (herd-parse-custom-actions raw) '("reload" "rotate-logs")))))

(ert-deftest herd-test-parse-custom-actions-absent ()
  "Return nil when no custom actions line exists."
  (should (null (herd-parse-custom-actions "? root\n  It is running.\n"))))

(ert-deftest herd-test-parse-log-file ()
  "Extract log file paths from known `herd status' phrasings."
  (should (equal (herd-parse-log-file "  Log file: /home/u/.local/state/log/m.log\n")
                 "/home/u/.local/state/log/m.log"))
  (should (equal (herd-parse-log-file "  It logs to /var/log/foo.log.\n")
                 "/var/log/foo.log"))
  (should (null (herd-parse-log-file "  It is running.\n"))))

(ert-deftest herd-test-matches-filter-p ()
  "Match services by type, state, and regexp."
  (let ((timer '(:name "mbsync-gmail" :marker "+" :type "timer"
                       :state "started" :section "Running timers"))
        (stopped '(:name "ssh-daemon" :marker "-" :type "service"
                         :state "stopped" :section "Stopped")))
    (should (herd--matches-filter-p timer "all" nil))
    (should (herd--matches-filter-p timer "timer" nil))
    (should-not (herd--matches-filter-p timer "service" nil))
    (should (herd--matches-filter-p timer "all" "mbsync"))
    (should (herd--matches-filter-p timer "all" "timers"))
    (should (herd--matches-filter-p stopped "stopped" nil))
    (should-not (herd--matches-filter-p stopped "started" nil))
    (should-not (herd--matches-filter-p stopped "all" "mbsync"))))

(ert-deftest herd-test-split-socket-spec ()
  "Split local and TRAMP-prefixed socket specs properly."
  (let ((home (expand-file-name "~/")))
    (should (equal (herd--split-socket-spec nil) (cons home nil)))
    (should (equal (herd--split-socket-spec "") (cons home nil)))
    (should (equal (herd--split-socket-spec "/run/user/1000/shepherd/socket")
                   (cons home "/run/user/1000/shepherd/socket")))
    (should (equal (herd--split-socket-spec "/sudo::/var/run/shepherd/socket")
                   '("/sudo::/" . "/var/run/shepherd/socket")))
    (should (equal (herd--split-socket-spec "/sudo::")
                   '("/sudo::/" . nil)))
    (should (equal (herd--split-socket-spec "/sudo::/")
                   '("/sudo::/" . nil)))
    (should (equal (herd--split-socket-spec
                    "/ssh:box|sudo:box:/var/run/shepherd/socket")
                   '("/ssh:box|sudo:box:/" . "/var/run/shepherd/socket")))))

(ert-deftest herd-test-build-args ()
  "Prepend `--socket=' only when a non-empty socket path is given."
  (should (equal (herd--build-args nil '("status")) '("status")))
  (should (equal (herd--build-args "" '("status")) '("status")))
  (should (equal (herd--build-args "/run/user/1000/shepherd/socket"
                                   '("start" "mbsync-gmail"))
                 '("--socket=/run/user/1000/shepherd/socket"
                   "start" "mbsync-gmail"))))

(ert-deftest herd-test-buffer-name ()
  "Format distinct buffer names per socket and remote host."
  (should (equal (herd--buffer-name nil "/home/u/") herd-buffer-name))
  (should (equal (herd--buffer-name "/run/user/1000/shepherd/socket" "/home/u/")
                 "*herd: /run/user/1000/shepherd/socket*"))
  (let ((sudo-sock-name (herd--buffer-name "/var/run/shepherd/socket" "/sudo::/"))
        (sudo-only-name (herd--buffer-name nil "/sudo::/")))
    (should (string-match-p
             "\\`\\*herd: /sudo:root@[^:/]+:/var/run/shepherd/socket\\*\\'"
             sudo-sock-name))
    (should (string-match-p
             "\\`\\*herd: /sudo:root@[^:/]+:\\*\\'"
             sudo-only-name))
    (should (equal-including-properties
             sudo-sock-name (substring-no-properties sudo-sock-name)))))

(ert-deftest herd-test-format-entry ()
  "Produce a 4-column `tabulated-list' entry with semantic faces."
  (let* ((svc '(:name "mbsync-gmail" :marker "+" :type "timer"
                      :state "started" :section "Running timers"))
         (entry (herd--format-entry svc))
         (cols (cadr entry)))
    (should (equal (car entry) "mbsync-gmail"))
    (should (= (length cols) 4))
    (should (equal (substring-no-properties (aref cols 0)) "mbsync-gmail"))
    (should (equal (substring-no-properties (aref cols 1)) "timer"))
    (should (equal (substring-no-properties (aref cols 2)) "started"))
    (should (equal (substring-no-properties (aref cols 3)) "Running timers"))
    (should (eq (get-text-property 0 'face (aref cols 1)) 'herd-type-timer))
    (should (eq (get-text-property 0 'face (aref cols 2)) 'herd-state-started))))

(ert-deftest herd-test-run-sync-error ()
  "Signal an error when `herd' exits non-zero instead of returning empty."
  (cl-letf (((symbol-function 'process-file)
             (lambda (_program _infile buffer _display &rest _args)
               (when buffer
                 (insert "herd: error: service 'nope' could not be found\n"))
               1)))
    (let ((err (should-error (herd--run-sync '("status" "nope")) :type 'error)))
      (should (string-match-p "could not be found" (error-message-string err))))))

(provide 'herd-test)
;;; herd-test.el ends here
