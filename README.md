# herd.el

A lightweight, zero-dependency Emacs interface for viewing and managing
[GNU Shepherd](https://www.gnu.org/software/shepherd/) services via the `herd`
CLI.

## Features

- Distinguishes **service**, **timer**, **one-shot**, and **transient** entries
  alongside raw Shepherd section headings (`Started`, `Running timers`,
  `One-shot`, `Stopped`, etc.).
- Runs from your user directory by default so unprivileged Guix Home instances
  are never hijacked by a stray `/sudo::` `default-directory`.
- Supports multiple sockets side by side via TRAMP prefixes (for example
  `/sudo::/var/run/shepherd/socket` or `/ssh:host|sudo:host:/var/run/shepherd/socket`).
- Executes service actions asynchronously without blocking Emacs, with a
  dedicated `*herd-output*` buffer popped on failures.
- First-class timer trigger (`t`), custom action discovery (`a`), log tailing
  (`l`), service docs (`D`), cached filtering (`/` and `f`), and safety
  confirmation before stopping or restarting `root`.
- Surfaces errors explicitly when `herd` fails instead of showing an empty list.

## Requirements

- Emacs 29.1 or newer
- GNU Shepherd `herd` executable in `exec-path` (or configure `herd-program`)

## Installation

### Local `load-path` with `use-package`

```elisp
(use-package herd
  :load-path "~/path/to/herd.el"
  :commands (herd))
```

### Customization

```elisp
;; Optional: point to a non-default executable or socket
(setq herd-program "herd")
(setq herd-default-socket nil)          ; nil = herd's own default socket
(setq herd-confirm-root-actions t)      ; confirm stop/restart on `root'
(setq herd-auto-refresh-on-action t)    ; auto-refresh after async success
```

## Usage

- `M-x herd` opens your default Shepherd instance (typically Guix Home under
  `$XDG_RUNTIME_DIR/shepherd/socket`).
- `C-u M-x herd` prompts for a socket path or TRAMP-prefixed spec (for example
  `/sudo::/var/run/shepherd/socket` to manage system services in a separate
  buffer alongside your user buffer).

### Keybindings (`herd-list-mode`)

|Key  |Command              |Description                                       |
|-----|---------------------|--------------------------------------------------|
|`RET`|`herd-status`        |Open detailed status buffer for service at point  |
|`s`  |`herd-start`         |Start service (async)                             |
|`k`  |`herd-stop`          |Stop service (async; confirms on `root`)          |
|`r`  |`herd-restart`       |Restart service (async; confirms on `root`)       |
|`e`  |`herd-enable`        |Enable service (async)                            |
|`d`  |`herd-disable`       |Disable service (async)                           |
|`t`  |`herd-trigger`       |Trigger a timer service immediately (async)       |
|`a`  |`herd-run-action`    |Run a custom action (auto-detected from status)   |
|`l`  |`herd-view-log`      |Open and tail the service log file                |
|`D`  |`herd-doc`           |Show `herd doc` output                            |
|`/`  |`herd-filter`        |Filter by regexp across name/type/state/section   |
|`f`  |`herd-filter-type`   |Filter by type or state (`timer`, `stopped`, etc.)|
|`c`  |`herd-clear-filter`  |Clear active filters                              |
|`@`  |`herd-select-socket` |Switch current buffer to another socket           |
|`S`  |`tabulated-list-sort`|Sort by current column                            |
|`g`  |`revert-buffer`      |Refresh service list                              |
|`q`  |`quit-window`        |Close buffer                                      |

Inside `*herd-status: <service>*` (`herd-status-mode`), `s`, `k`, `r`, `e`, `d`,
`t`, `a`, `l`, `D`, `g`, and `q` operate directly on that service.

## Development

```sh
make check   # byte-compile with warnings as errors, then run ERT tests
make test    # run ERT tests only
make compile # byte-compile herd.el only
make clean   # remove compiled .elc files
```

## License

GPL-3.0-or-later
