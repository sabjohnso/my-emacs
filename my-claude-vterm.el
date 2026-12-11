;;; my-claude-vterm.el --- Claude Code in vterm with reduced flicker -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Run Claude Code (and other LLMs) inside Emacs vterm with fixes for:
;; - Cursor disappearing due to DECSCUSR/DECTCEM escape sequences
;; - Flickering from unsupported DEC Mode 2026 (synchronized output)
;; - Broken copy-mode navigation (fake newlines, invisible cursor)
;; - No notification when Claude finishes
;; - C-c C-c mapped to ESC (Claude's cancel/interrupt)
;; - Unnecessary terminal reflows on vertical-only resizes
;; - Suggestion text invisible (SGR 2 dim not supported by libvterm)
;; - No cursor cue when buffer is unfocused or in copy-mode
;; - Prompt out of view when a window shows the buffer again (all vterm buffers)
;; - Lost scrollback: C-c C-l shows the session transcript (my-claude-transcript.el)
;;
;; Techniques cherry-picked from claude-code.el and claudemacs.

(require 'cl-lib)
;; The transcript viewer is a separate module.  Load it on first use.
(autoload 'my-claude-transcript "my-claude-transcript" nil t)

(use-package vterm
  :ensure t
  :commands (vterm vterm-mode)
  :custom
  ;; Keep long Claude conversations in the scrollback.  100000 is the
  ;; largest value that the vterm module accepts (SB_MAX).
  (vterm-max-scrollback 100000)
  :bind (:map vterm-mode-map
         ("<f5>" . compile)
         ("<f11>" . toggle-frame-fullscreen)))

(declare-function vterm-mode "vterm")
(declare-function vterm-send-string "vterm")
(declare-function vterm-send-key "vterm")
(declare-function vterm-send "vterm")
(declare-function vterm-send-next-key "vterm")
(declare-function vterm-reset-cursor-point "vterm")
(declare-function vterm--filter "vterm")

(defgroup my-claude-vterm nil
  "Run Claude Code and other LLMs in a vterm buffer."
  :group 'external
  :prefix "my-")

(defface my-claude-suggestion
  '((((background dark))  :foreground "#808080" :slant italic)
    (((background light)) :foreground "#999999" :slant italic)
    (t                     :slant italic))
  "Face for Claude Code suggestion/ghost text.
Claude Code sends SGR 2 (dim) for inline suggestions, but
libvterm does not support the dim attribute.  This face defines
the substitute appearance: its foreground color and italic style
are translated into ANSI escapes that vterm can render."
  :group 'my-claude-vterm)

(defvar-local my--llm-vterm-command nil
  "The base command (e.g. \"claude\" or \"codex\") running in this buffer.
Set when the buffer is created; used by `my-claude-restart' to
relaunch the correct command.")

(defconst my--llm-resume-args-alist
  '(("claude" . ("--continue"))
    ("codex"  . ("resume" "--last")))
  "Alist mapping an LLM command name to the CLI arguments that
resume its most recent session for the current directory.")

(defun my--llm-resume-args (command)
  "Return the resume arguments for COMMAND, or nil if COMMAND is unknown."
  (cdr (assoc command my--llm-resume-args-alist)))

(defconst my--llm-env-alist
  '(("claude" . (("CLAUDE_CODE_DISABLE_ALTERNATE_SCREEN" . "1"))))
  "Alist mapping an LLM command name to the environment variables
that the command gets when it starts in vterm.  Each variable is
a (NAME . VALUE) pair.

Claude Code draws on the alternate screen by default.  vterm does
not keep alternate-screen output in its scrollback, so the
conversation cannot be scrolled back.  The classic renderer draws
on the main screen and the output goes into the scrollback.")

(defun my--llm-env (command)
  "Return the shell assignments for the environment of COMMAND.
Each assignment is a NAME=VALUE string with VALUE quoted for the
shell.  Return nil if COMMAND needs no environment variables."
  (mapcar (lambda (variable)
            (concat (car variable) "=" (shell-quote-argument (cdr variable))))
          (cdr (assoc command my--llm-env-alist))))

(defun my--llm-vterm-launch-command (command extra-args)
  "Return the shell command that starts COMMAND with EXTRA-ARGS.
The environment assignments from `my--llm-env' come first."
  (mapconcat #'identity
             (append (my--llm-env command)
                     (list (my--llm-vterm-full-command command extra-args)))
             " "))

(defun my--llm-vterm-full-command (command extra-args)
  "Return the shell command string for COMMAND with EXTRA-ARGS appended."
  (mapconcat #'identity (cons command extra-args) " "))


;;;; ---------------------------------------------------------------
;;;; Public API
;;;; ---------------------------------------------------------------

;;;###autoload
(defun my-claude ()
  "Run Claude Code in a vterm buffer named *claude-<directory>*."
  (interactive)
  (my--run-llm-in-vterm "claude"))

;;;###autoload
(defun my-codex ()
  "Run Codex in a vterm buffer named *codex-<directory>*."
  (interactive)
  (my--run-llm-in-vterm "codex"))

;;;###autoload
(defun my-claude-restart ()
  "Restart the LLM running in the current vterm buffer.
Kills the running process and buffer, then starts a fresh process
with the same command in the same directory and buffer name,
resuming the most recent conversation for that directory (see
`my--llm-resume-args-alist' for the resume arguments used per
command)."
  (interactive)
  (let ((session (my--llm-vterm-kill-current)))
    (unless session
      (user-error "Buffer was not killed; not restarting"))
    (let ((command           (plist-get session :command))
          (default-directory (plist-get session :directory)))
      (my--llm-vterm-create-buffer
       (plist-get session :name) command (my--llm-resume-args command)))))

;;;###autoload
(defun my-claude-quit ()
  "Quit the LLM running in the current vterm buffer.
Kills the process and the buffer directly, which avoids Claude
Code's exit screen and the keys it expects there.  The LLM is not
given the chance to shut down whatever it started in the
background; use its own exit path when that matters."
  (interactive)
  (my--llm-vterm-kill-current))

;;;###autoload
(defun vterm-directory ()
  "Run vterm in a buffer named *vterm-<directory>*.
<directory> is the last component of `default-directory'.  If
that buffer exists, select it and do not start a second vterm.
Two directories with the same last component share one buffer."
  (interactive)
  (let ((buf-name (my--vterm-directory-buffer-name default-directory)))
    (if (get-buffer buf-name)
        (pop-to-buffer buf-name)
      (vterm buf-name))))

(defun my--vterm-directory-buffer-name (directory)
  "Return the vterm buffer name for DIRECTORY: *vterm-<last component>*.
A root directory has no last component, so its full name is used."
  (let* ((file-name (directory-file-name directory))
         (last      (file-name-nondirectory file-name)))
    (format "*vterm-%s*" (if (string-empty-p last) file-name last))))


;;;; ---------------------------------------------------------------
;;;; Server management
;;;; ---------------------------------------------------------------

(defun my--claude-server-name ()
  "Return a unique server name for this Emacs instance.
Format: claude-<directory>-<pid>, where <directory> is the
`default-directory' basename and <pid> is `emacs-pid'."
  (let ((dir-name (file-name-nondirectory
                   (directory-file-name default-directory))))
    (format "claude-%s-%d" dir-name (emacs-pid))))

(defun my--claude-pid-alive-p (pid)
  "Return non-nil if PID is a running process.
Checks for /proc/<pid> existence (Linux)."
  (file-directory-p (format "/proc/%d" pid)))

(defun my--claude-stale-sockets (project-dir)
  "Return alist of stale server sockets for PROJECT-DIR.
Each element is (SOCKET-NAME . PID).  A socket is stale when its
name matches claude-<PROJECT-DIR>-<pid> but the PID differs from
the current Emacs process."
  (let ((pattern (format "^claude-%s-\\([0-9]+\\)$"
                         (regexp-quote project-dir)))
        (my-pid (emacs-pid))
        result)
    (when (and (boundp 'server-socket-dir)
               server-socket-dir
               (file-directory-p server-socket-dir))
      (dolist (file (directory-files server-socket-dir nil pattern))
        (when (string-match pattern file)
          (let ((pid (string-to-number (match-string 1 file))))
            (unless (= pid my-pid)
              (push (cons file pid) result))))))
    (nreverse result)))

(defun my--claude-clean-stale-sockets (project-dir)
  "Remove stale server sockets for PROJECT-DIR.
Dead PIDs are silently cleaned up.  Live PIDs prompt the user
with `y-or-n-p' before attempting `server-force-delete' via
emacsclient."
  (dolist (entry (my--claude-stale-sockets project-dir))
    (let ((socket-name (car entry))
          (pid         (cdr entry)))
      (if (not (my--claude-pid-alive-p pid))
          ;; Dead PID — silently remove the stale socket
          (let ((socket-path (expand-file-name socket-name
                                               server-socket-dir)))
            (when (file-exists-p socket-path)
              (delete-file socket-path)))
        ;; Live PID — warn and offer to kill
        (display-warning
         'my-claude-vterm
         (format "Found existing server %s (PID %d)" socket-name pid))
        (when (y-or-n-p
               (format "Kill stale server %s (PID %d)? " socket-name pid))
          (ignore-errors
            (call-process "emacsclient" nil nil nil
                          "-s" socket-name
                          "--eval" "(server-force-delete)")))))))

(defun my-claude-ensure-server ()
  "Ensure an Emacs server is running and return its name.
If `server-process' is already non-nil, return the existing
`server-name' without disruption.  Otherwise, clean stale
sockets, set `server-name', and call `server-start'."
  (require 'server)
  (if server-process
      server-name
    (let* ((dir-name (file-name-nondirectory
                      (directory-file-name default-directory)))
           (name     (my--claude-server-name)))
      (my--claude-clean-stale-sockets dir-name)
      (setq server-name name)
      (server-start)
      name)))

(defun my--claude-make-command (command server-name)
  "Return COMMAND prefixed with EMACS_SOCKET_NAME=SERVER-NAME.
EMACS_SOCKET_NAME is the standard Emacs variable that emacsclient
uses for socket discovery, so hook scripts calling emacsclient
will find the correct server automatically."
  (format "EMACS_SOCKET_NAME=%s %s"
          (shell-quote-argument server-name)
          command))


;;;; ---------------------------------------------------------------
;;;; Session lookup
;;;; ---------------------------------------------------------------

;; One Emacs server can serve several Claude Code sessions.  The
;; socket identifies the server, not the session.  A shell of a
;; session gives its process ID (PID); the chain of parent processes
;; of that PID contains the agent process of the session buffer.
;; For vterm, that process is the process of the buffer.  For other
;; session types, a function in `my-claude-session-buffer-alist-functions'
;; gives the buffer.

(defun my-claude-session-read-buffer (pid)
  "Return the text of the buffer that the user works in next to PID.
PID is the PID of a shell in a Claude Code session.  The buffer is
the one in the window of `my--claude-work-window'."
  (let ((work (my--claude-work-window (my--claude-require-session-window pid))))
    (unless work
      (user-error "No window shows another buffer next to the session"))
    (with-current-buffer (window-buffer work)
      (save-restriction
        (widen)
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun my-claude-session-open-file (pid file line)
  "Show FILE at LINE next to the session of PID, and return the window.
PID is the PID of a shell in a Claude Code session.  The selected
window does not change."
  (let* ((buffer (find-file-noselect file))
         (window (my--claude-show-next-to
                  (my--claude-require-session-window pid) buffer)))
    (set-window-point window (my--claude-line-position buffer line))
    window))

(defun my--claude-require-session-window (pid)
  "Return the session window of PID, or signal a `user-error'."
  (or (my--claude-session-window (my--claude-require-session pid))
      (user-error "No window shows the session buffer")))

(defun my--claude-require-session (pid)
  "Return the session buffer of PID, or signal a `user-error'."
  (or (my-claude-session-buffer pid)
      (user-error "No Claude Code session buffer for PID %d" pid)))

(defun my-claude-session-buffer (pid)
  "Return the buffer whose process is PID or a parent of PID.
Return nil when no buffer has such a process."
  (my--claude-match-session-buffer
   (my--claude-ancestor-pids pid #'my--claude-process-parent-pid)
   (my--claude-process-buffer-alist)))

(defun my--claude-ancestor-pids (pid parent-fn)
  "Return the list of PID and its parent PIDs, nearest first.
PARENT-FN takes a PID and returns its parent PID or nil.  The list
ends at PID 1, at a PID with no parent, or before a PID that the
list already contains."
  (cl-loop for current = pid then (funcall parent-fn current)
           while (and current (not (memql current chain)))
           collect current into chain
           until (eql current 1)
           finally return chain))

(defun my--claude-process-parent-pid (pid)
  "Return the parent PID of the process PID, or nil."
  (alist-get 'ppid (process-attributes pid)))

(defun my--claude-match-session-buffer (pids pid-buffer-alist)
  "Return the buffer of the first of PIDS in PID-BUFFER-ALIST, or nil."
  (seq-some (lambda (pid) (alist-get pid pid-buffer-alist)) pids))

(defvar my-claude-session-buffer-alist-functions
  (list #'my--claude-live-process-buffer-alist)
  "Functions that give the session buffers of processes.
Each function takes no arguments and returns an alist from a PID to
a session buffer.  Add a function for each type of session whose
buffer is not the process buffer of its agent.  Use `add-hook' and
`remove-hook' with no LOCAL argument to change this list.")

(defun my--claude-process-buffer-alist ()
  "Return the alists of `my-claude-session-buffer-alist-functions', appended.
A provider that signals an error gives no entries, so that one type of
session cannot stop the lookup for the other types."
  (seq-mapcat #'my--claude-call-provider
              my-claude-session-buffer-alist-functions))

(defun my--claude-call-provider (provider)
  "Return the alist of PROVIDER, or nil and a message if PROVIDER fails."
  (condition-case err
      (funcall provider)
    (error
     (message "Session provider %S failed: %s"
              provider (error-message-string err))
     nil)))

(defun my--claude-live-process-buffer-alist ()
  "Return an alist from the PID of each process to its live buffer.
A killed buffer can stay in a process until the process exits, so
skip processes whose buffer is not live."
  (cl-loop for process in (process-list)
           for buffer = (process-buffer process)
           when (buffer-live-p buffer)
           collect (cons (process-id process) buffer)))

(defun my--claude-session-window (buffer)
  "Return the most recently used window that shows BUFFER, or nil."
  (my--claude-most-recent-window (get-buffer-window-list buffer 'never t)))

(defun my--claude-work-window (session-window)
  "Return the window that the user works in next to SESSION-WINDOW, or nil.
The result is the most recently used window in the frame of
SESSION-WINDOW that does not show the buffer of SESSION-WINDOW."
  (let ((session (window-buffer session-window)))
    (my--claude-most-recent-window
     (seq-remove (lambda (window) (eq (window-buffer window) session))
                 (window-list (window-frame session-window) 'never
                              (frame-first-window session-window))))))

(defun my--claude-most-recent-window (windows)
  "Return the window of WINDOWS with the largest use time, or nil.
On a tie, return the first such window."
  (seq-reduce (lambda (best window)
                (if (or (null best)
                        (> (window-use-time window) (window-use-time best)))
                    window
                  best))
              windows nil))

(defun my--claude-show-next-to (session-window buffer)
  "Show BUFFER next to SESSION-WINDOW and return the window that shows it.
Use the window of `my--claude-work-window'.  When there is no such
window, let `display-buffer' find a window other than SESSION-WINDOW.
Signal a `user-error' when no window can show BUFFER."
  (let ((work (my--claude-work-window session-window)))
    (if work
        (with-selected-window work
          (switch-to-buffer buffer t t)
          work)
      (or (with-selected-window session-window
            (display-buffer buffer '(nil (inhibit-same-window . t))))
          (user-error "No window can show %s" (buffer-name buffer))))))

(defun my--claude-line-position (buffer line)
  "Return the position of the start of LINE in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- line))
      (point))))


;;;; ---------------------------------------------------------------
;;;; Buffer setup
;;;; ---------------------------------------------------------------

(defun my--run-llm-in-vterm (command)
  "Run COMMAND in a vterm buffer named *COMMAND-<directory>*.
Create the buffer if it does not exist, then apply all vterm
configuration via `my--llm-vterm-configure'.
Ensures an Emacs server is running so Claude Code hooks can call
back via emacsclient."
  (require 'vterm)
  (let* ((dir-name (file-name-nondirectory
                    (directory-file-name default-directory)))
         (buf-name (format "*%s-%s*" command dir-name)))
    (if (get-buffer buf-name)
        (pop-to-buffer buf-name)
      (my--llm-vterm-create-buffer buf-name command))))

(defun my--llm-vterm-shell-line (command extra-args server-name)
  "Return the shell line that starts COMMAND with EXTRA-ARGS in vterm.
The line tells COMMAND the Emacs server SERVER-NAME and sets the
environment from `my--llm-env'."
  (my--claude-make-command (my--llm-vterm-launch-command command extra-args)
                           server-name))

(defun my--llm-vterm-session ()
  "Return a plist recording the LLM session in the current buffer."
  (list :command   my--llm-vterm-command
        :name      (buffer-name)
        :directory default-directory))

(defun my--llm-vterm-kill-current ()
  "Kill the current LLM vterm buffer together with its process.
Return the session recorded by `my--llm-vterm-session', captured
before the buffer holding it is destroyed, or nil when the kill
was vetoed and the buffer survives.  Signal a `user-error' when
the current buffer runs no LLM.  The process exits without the
usual confirmation prompt."
  (unless my--llm-vterm-command
    (user-error "Not a Claude/Codex vterm buffer"))
  (let ((session (my--llm-vterm-session))
        (proc    (get-buffer-process (current-buffer))))
    (when proc
      (set-process-query-on-exit-flag proc nil))
    (and (kill-buffer) session)))

(defun my--llm-vterm-create-buffer (buf-name command &optional extra-args)
  "Create and configure a new vterm buffer BUF-NAME running COMMAND.
EXTRA-ARGS, if non-nil, is a list of extra command-line arguments
appended to COMMAND (for example, to resume a prior session).
Uses `default-directory' as the buffer's working directory."
  (require 'vterm)
  (let* ((shell-cmd (my--llm-vterm-shell-line
                     command extra-args (my-claude-ensure-server)))
         (buf       (generate-new-buffer buf-name)))
    (with-current-buffer buf
      (vterm-mode)
      (setq-local my--llm-vterm-command command)
      (my--llm-vterm-configure)
      (vterm-send-string (concat shell-cmd "\n")))
    (pop-to-buffer buf)))

(defun my--llm-vterm-configure ()
  "Apply all Claude-specific vterm settings to the current buffer.
Must be called after `vterm-mode' has been activated."

  ;; -- Cursor fix --
  (setq-local cursor-type nil)
  (setq-local cursor-in-non-selected-windows 'hollow)

  ;; -- Scroll stabilization --
  (setq-local scroll-conservatively 10000)
  (setq-local scroll-margin 0)
  (setq-local auto-window-vscroll nil)
  (setq-local scroll-step 1)
  (setq-local line-spacing 0)

  ;; -- Anti-flicker buffer-local variables --
  (setq-local my--vterm-output-buffer "")
  (setq-local my--vterm-flush-timer nil)
  (setq-local my--vterm-notify-timer nil)
  (setq-local my--vterm-cached-size nil)

  ;; -- Copy-mode: keep fake (wrap) newlines so copied text preserves
  ;; the on-screen line breaks instead of collapsing wrapped
  ;; paragraphs into one long line.  (Trade-off: isearch will not
  ;; match a phrase that straddles a wrap point.)
  (when (boundp 'vterm-copy-mode-remove-fake-newlines)
    (setq-local vterm-copy-mode-remove-fake-newlines nil))

  ;; -- Copy: strip Claude's left gutter from killed text --
  (setq-local filter-buffer-substring-function
              #'my--vterm-filter-buffer-substring)

  ;; -- Display table: replace U+23FA (⏺) with ✽ --
  (my--llm-vterm-setup-display-table)

  ;; -- Keybindings --
  (my--llm-vterm-setup-keymap)

  ;; -- Hooks (buffer-local) --
  (add-hook 'vterm-copy-mode-hook #'my--llm-vterm-copy-mode-hook nil t)
  (add-hook 'kill-buffer-hook #'my--llm-vterm-teardown nil t)

  ;; -- Install advice (buffer-aware) --
  (my--llm-vterm-install-advice))


;;;; ---------------------------------------------------------------
;;;; Anti-flicker filter
;;;; ---------------------------------------------------------------

(defvar-local my--vterm-output-buffer ""
  "Accumulated output waiting to be flushed as a single batch.")

(defvar-local my--vterm-flush-timer nil
  "Timer that flushes accumulated output.")

(defvar-local my--vterm-notify-timer nil
  "Debounce timer for desktop notifications.")

(defvar-local my--vterm-dim-escape nil
  "Cached ANSI escape string replacing SGR 2 (dim) in this buffer.
Computed lazily from the `my-claude-suggestion' face.")


;;;; ---------------------------------------------------------------
;;;; SGR 2 (dim) translation
;;;; ---------------------------------------------------------------

(defun my--vterm-compute-dim-escape ()
  "Return an ANSI escape approximating SGR 2 (dim).
Derives the foreground color from `my-claude-suggestion' and adds
italic (SGR 3).  Uses 24-bit true-color escapes."
  (let* ((fg  (face-foreground 'my-claude-suggestion nil t))
         (rgb (when fg (color-values fg)))
         (r   (if rgb (/ (nth 0 rgb) 256) 128))
         (g   (if rgb (/ (nth 1 rgb) 256) 128))
         (b   (if rgb (/ (nth 2 rgb) 256) 128)))
    (format "\033[3;38;2;%d;%d;%dm" r g b)))

(defun my--vterm-translate-dim (output)
  "Replace SGR 2 (dim) escapes in OUTPUT with italic + face color.
libvterm silently discards SGR 2, so Claude Code suggestion text
appears identical to user input.  This substitutes a visible
approximation derived from `my-claude-suggestion'."
  (when (string-match-p "\033\\[0?2m" output)
    (unless my--vterm-dim-escape
      (setq my--vterm-dim-escape (my--vterm-compute-dim-escape)))
    (setq output
          (replace-regexp-in-string
           "\033\\[0?2m" my--vterm-dim-escape output t t)))
  output)


(defconst my--vterm-redraw-pattern
  "\033\\[[0-9]*;[0-9]*H\\|\033\\[[0-9]*K\\|\033\\[?25[lh]"
  "Regexp matching cursor-positioning, line-clearing, and cursor
visibility escape sequences that indicate a full redraw.")

(defconst my--vterm-escape-pattern "\033\\["
  "Regexp matching the start of any CSI escape sequence.")

(defconst my--vterm-min-escapes-for-batch 3
  "Minimum number of escape sequences in a chunk before we batch it.")

(defun my--vterm-looks-like-redraw-p (output)
  "Return non-nil if OUTPUT looks like a screen redraw.
Checks for at least `my--vterm-min-escapes-for-batch' escape
sequences and at least one cursor-positioning or line-clearing sequence."
  (and (>= (my--vterm-count-matches my--vterm-escape-pattern output)
            my--vterm-min-escapes-for-batch)
       (string-match-p my--vterm-redraw-pattern output)))

(defun my--vterm-count-matches (pattern string)
  "Count non-overlapping occurrences of PATTERN in STRING."
  (let ((count 0)
        (start 0))
    (while (string-match pattern string start)
      (setq count (1+ count)
            start (match-end 0)))
    count))

(defun my--vterm-flush-output (buf)
  "Flush accumulated output in BUF through the original vterm filter."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (> (length my--vterm-output-buffer) 0)
        (let ((output my--vterm-output-buffer)
              (proc (get-buffer-process buf)))
          (setq my--vterm-output-buffer "")
          (setq my--vterm-flush-timer nil)
          (when proc
            (let ((inhibit-redisplay t))
              (my--vterm-original-filter proc output))))))))

(defun my--vterm-filter-advice (orig-fn proc output)
  "Around advice for `vterm--filter'.
Buffers redraw-heavy output and flushes it in a single batch
after a short delay.  Normal text passes through immediately.
Also detects BEL character for notifications."
  (let ((buf (process-buffer proc)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        ;; Translate unsupported SGR 2 (dim) to visible attributes
        (setq output (my--vterm-translate-dim output))
        ;; Bell detection
        (when (string-match-p "\a" output)
          (my--llm-vterm-notify buf))
        ;; Anti-flicker batching
        (if (my--vterm-looks-like-redraw-p output)
            (progn
              (setq my--vterm-output-buffer
                    (concat my--vterm-output-buffer output))
              (when my--vterm-flush-timer
                (cancel-timer my--vterm-flush-timer))
              (setq my--vterm-flush-timer
                    (run-at-time 0.01 nil
                                 #'my--vterm-flush-output buf)))
          ;; Not a redraw — flush any pending output first, then pass through
          (when (> (length my--vterm-output-buffer) 0)
            (let ((pending my--vterm-output-buffer))
              (setq my--vterm-output-buffer "")
              (when my--vterm-flush-timer
                (cancel-timer my--vterm-flush-timer)
                (setq my--vterm-flush-timer nil))
              (let ((inhibit-redisplay t))
                (funcall orig-fn proc pending))))
          (funcall orig-fn proc output))))))

(defun my--vterm-original-filter (proc output)
  "Call the original `vterm--filter' without our advice.
We remove advice temporarily to avoid recursion."
  (advice-remove 'vterm--filter #'my--vterm-filter-advice)
  (unwind-protect
      (vterm--filter proc output)
    (advice-add 'vterm--filter :around #'my--vterm-filter-advice)))


;;;; ---------------------------------------------------------------
;;;; Advice management (global, reference-counted)
;;;; ---------------------------------------------------------------

(defvar my--llm-vterm-buffer-count 0
  "Number of active LLM vterm buffers.
Advice is installed when this goes above 0, removed when it returns to 0.")

(defun my--llm-vterm-install-advice ()
  "Install vterm--filter advice if not already present."
  (cl-incf my--llm-vterm-buffer-count)
  (unless (advice-member-p #'my--vterm-filter-advice 'vterm--filter)
    (advice-add 'vterm--filter :around #'my--vterm-filter-advice))
  (unless (advice-member-p #'my--vterm-resize-advice
                           'vterm--window-adjust-process-window-size)
    (advice-add 'vterm--window-adjust-process-window-size
                :around #'my--vterm-resize-advice)))

(defun my--llm-vterm-teardown ()
  "Remove advice when no LLM vterm buffers remain.
Intended for `kill-buffer-hook'."
  (when my--vterm-flush-timer
    (cancel-timer my--vterm-flush-timer))
  (when my--vterm-notify-timer
    (cancel-timer my--vterm-notify-timer))
  (cl-decf my--llm-vterm-buffer-count)
  (when (<= my--llm-vterm-buffer-count 0)
    (setq my--llm-vterm-buffer-count 0)
    (advice-remove 'vterm--filter #'my--vterm-filter-advice)
    (advice-remove 'vterm--window-adjust-process-window-size
                   #'my--vterm-resize-advice)))


;;;; ---------------------------------------------------------------
;;;; Cursor fix (copy-mode)
;;;; ---------------------------------------------------------------

(defun my--llm-vterm-copy-mode-hook ()
  "Toggle cursor visibility when entering/leaving vterm copy mode."
  (if vterm-copy-mode
      (progn
        (setq-local cursor-type 'hollow)
        (my--llm-vterm-buttonize-files)
        ;; Override vterm-copy-mode-map's RET via minor-mode-overriding-map-alist
        ;; (minor mode maps outrank the local map, so use-local-map can't win)
        (let ((map (make-sparse-keymap)))
          (set-keymap-parent map vterm-copy-mode-map)
          (define-key map (kbd "RET") #'my--vterm-file-link-ret)
          (define-key map [return]    #'my--vterm-file-link-ret)
          (setq-local minor-mode-overriding-map-alist
                      (list (cons 'vterm-copy-mode map)))))
    (progn
      (setq-local cursor-type nil)
      (setq-local minor-mode-overriding-map-alist nil)
      ;; Restore our keymap — vterm replaces the local map on copy-mode exit
      (my--llm-vterm-setup-keymap))))


;;;; ---------------------------------------------------------------
;;;; Prompt visibility
;;;; ---------------------------------------------------------------

;; vterm scrolls only the selected window, and only when it redraws.
;; A buffer that gets output while no window shows it comes back at
;; its old position.

(add-hook 'vterm-mode-hook #'my--vterm-follow-prompt)
(add-hook 'minibuffer-setup-hook #'my--vterm-record-minibuffer-opener)

(defun my--vterm-follow-prompt ()
  "Show the prompt when a window shows this buffer or becomes selected."
  (add-hook 'window-buffer-change-functions #'my--vterm-show-prompt nil t)
  (add-hook 'window-selection-change-functions
            #'my--vterm-selection-change nil t))

(defun my--vterm-selection-change (window)
  "Show the prompt in WINDOW if WINDOW is now the selected window.
If the user selects WINDOW with the mouse, WINDOW keeps its
position, because a drag must not scroll the text.  If the
selection returns from a minibuffer that WINDOW opened, WINDOW
also keeps its position."
  (unless (or (not (eq window (selected-window)))
              (mouse-event-p last-input-event)
              (my--vterm-minibuffer-return-p window))
    (my--vterm-show-prompt window)))

(defvar my--vterm-minibuffer-opener nil
  "The window that opened the most recent minibuffer.")

(defun my--vterm-record-minibuffer-opener ()
  "Record the window that opened the minibuffer.
A minibuffer that another minibuffer opens does not count."
  (let ((opener (minibuffer-selected-window)))
    (unless (window-minibuffer-p opener)
      (setq my--vterm-minibuffer-opener opener))))

(defun my--vterm-minibuffer-return-p (window)
  "Return non-nil if WINDOW gets the selection back from its minibuffer."
  (and (window-minibuffer-p (old-selected-window))
       (eq window my--vterm-minibuffer-opener)))

(defun my--vterm-show-prompt (window)
  "Show the terminal cursor and the last screen rows in WINDOW.
Do nothing in `vterm-copy-mode'."
  (with-current-buffer (window-buffer window)
    (unless (bound-and-true-p vterm-copy-mode)
      (set-window-point window (my--vterm-cursor-position))
      (set-window-start
       window (my--vterm-last-rows-start (my--vterm-window-rows window))))))

(defun my--vterm-cursor-position ()
  "Return the position of the terminal cursor in the current buffer."
  (save-excursion
    (vterm-reset-cursor-point)
    (point)))

(defun my--vterm-window-rows (window)
  "Return the number of full rows that WINDOW shows at its text scale."
  (with-selected-window window
    (floor (window-screen-lines))))

(defun my--vterm-last-rows-start (rows)
  "Return the position where the last ROWS lines of the buffer start.
vterm ends its buffer with a newline.  The empty line after that
newline is not a screen row."
  (save-excursion
    (goto-char (point-max))
    (forward-line (- (if (bolp) 0 1) rows))
    (point)))


;;;; ---------------------------------------------------------------
;;;; Copy dedent (strip Claude's left gutter)
;;;; ---------------------------------------------------------------

(defun my--vterm-line-indent (line)
  "Return the count of leading space characters in LINE."
  (if (string-match "\\`[ ]*" line) (match-end 0) 0))

(defun my--vterm-blank-line-p (line)
  "Return non-nil if LINE contains only whitespace."
  (string-match-p "\\`[ \t]*\\'" line))

(defun my--vterm-common-indent (lines)
  "Return the smallest leading-space indent among the non-blank LINES.
Blank lines are ignored so they cannot force the result to zero.
Returns 0 when every line is blank."
  (let ((indents (delq nil
                       (mapcar (lambda (l)
                                 (unless (my--vterm-blank-line-p l)
                                   (my--vterm-line-indent l)))
                               lines))))
    (if indents (apply #'min indents) 0)))

(defun my--vterm-dedent (text)
  "Remove the indentation common to every non-blank line of TEXT.
This strips Claude Code's fixed left gutter while preserving the
relative indentation of the content (for example, code blocks).
Text properties on TEXT are preserved."
  (let* ((lines  (split-string text "\n"))
         (common (my--vterm-common-indent lines)))
    (if (zerop common)
        text
      (mapconcat
       (lambda (l)
         (substring l (min common (my--vterm-line-indent l))))
       lines "\n"))))

(defun my--vterm-trim-trailing (text)
  "Remove trailing space and tab characters from every line of TEXT.
Claude Code pads each row out to the full terminal width with
spaces; this drops that padding.  Text properties on the retained
portions are preserved."
  (replace-regexp-in-string "[ \t]+$" "" text))

(defun my--vterm-filter-buffer-substring (beg end &optional delete)
  "Buffer-local `filter-buffer-substring-function' for LLM vterm buffers.
Delegate to the standard filter, then dedent the result so copied
text does not carry Claude's left gutter, and drop the trailing
whitespace Claude uses to pad rows.  BEG, END and DELETE have the
same meaning as in `filter-buffer-substring'."
  (my--vterm-trim-trailing
   (my--vterm-dedent (buffer-substring--filter beg end delete))))


;;;; ---------------------------------------------------------------
;;;; File navigation (file:line buttons in copy-mode)
;;;; ---------------------------------------------------------------

(declare-function vterm-copy-mode-done "vterm")

(defun my--vterm-file-link-ret ()
  "Follow file link at point, or fall through to `vterm-copy-mode-done'."
  (interactive)
  (if (button-at (point))
      (push-button)
    (vterm-copy-mode-done nil)))

(define-button-type 'my-vterm-file-link
  'face 'compilation-info
  'follow-link t
  'action #'my--vterm-file-link-action
  'help-echo "RET or mouse-1: visit this file location")

(defun my--vterm-file-link-action (button)
  "Open the file at the location stored in BUTTON properties."
  (let ((file (button-get button 'my-file))
        (line (button-get button 'my-line))
        (col  (button-get button 'my-col)))
    (when (file-exists-p file)
      (pop-to-buffer (find-file-noselect file))
      (when line
        (goto-char (point-min))
        (forward-line (1- line))
        (when col (forward-char (1- col)))))))

(defconst my--vterm-file-extensions
  (concat "el\\|py\\|js\\|ts\\|tsx\\|jsx\\|json\\|rs\\|go\\|rb"
          "\\|c\\|h\\|cpp\\|hpp\\|cc\\|hh\\|java\\|kt\\|scala"
          "\\|ml\\|mli\\|re\\|rei\\|hs\\|lhs\\|clj\\|cljs\\|cljc"
          "\\|ex\\|exs\\|erl\\|hrl\\|sh\\|bash\\|zsh\\|fish"
          "\\|pl\\|pm\\|lua\\|vim\\|rkt\\|scm\\|lisp\\|cl\\|asd\\|fnl"
          "\\|zig\\|nim\\|v\\|sv\\|r\\|R\\|jl\\|dart\\|swift"
          "\\|m\\|mm\\|cs\\|fs\\|fsx\\|php"
          "\\|css\\|scss\\|sass\\|less\\|html\\|htm\\|xml\\|svg"
          "\\|json\\|yaml\\|yml\\|toml\\|ini\\|cfg\\|conf\\|lock"
          "\\|md\\|org\\|rst\\|txt\\|tex\\|bib\\|csv"
          "\\|sql\\|graphql\\|proto"
          "\\|cmake\\|mk\\|dockerfile\\|tf\\|hcl\\|nix\\|dhall")
  "Known file extensions for source, config, and text files.")

(defconst my--vterm-file-link-pattern
  (concat
   "\\(?:^\\|[[:space:]\"'(`]\\)"
   "\\([-a-zA-Z0-9_.~/]+\\.\\(?:" my--vterm-file-extensions "\\)\\>\\)"
   "\\(?::\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\)?")
  "Regexp matching file paths with optional :line[:col].
Group 1 = file path, group 2 = line (may be nil), group 3 = column (may be nil).")

(defun my--vterm-resolve-file (raw-file project-files-cache)
  "Resolve RAW-FILE to an absolute path.
Try expand-file-name first.  For bare filenames (no directory
separator), fall back to searching PROJECT-FILES-CACHE for a
unique match by basename."
  (let ((expanded (expand-file-name raw-file)))
    (if (file-exists-p expanded)
        expanded
      (when (and (not (string-match-p "/" raw-file))
                 project-files-cache)
        (let ((matches (seq-filter
                        (lambda (f)
                          (string= (file-name-nondirectory f) raw-file))
                        project-files-cache)))
          (when (= (length matches) 1)
            (car matches)))))))

(defun my--llm-vterm-buttonize-files ()
  "Scan buffer for file path patterns and add buttons.
Only creates buttons for files that exist on disk."
  (remove-overlays (point-min) (point-max) 'category 'my-vterm-file-link)
  (let ((proj-files (ignore-errors
                      (require 'project)
                      (when-let ((proj (project-current nil)))
                        (project-files proj)))))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward my--vterm-file-link-pattern nil t)
        (let* ((raw-file (match-string-no-properties 1))
               (file (my--vterm-resolve-file raw-file proj-files))
               (line (when (match-string 2)
                       (string-to-number (match-string-no-properties 2))))
               (col  (when (match-string 3)
                       (string-to-number (match-string-no-properties 3)))))
          (when file
            (make-button (match-beginning 1) (match-end 0)
                         'type 'my-vterm-file-link
                         'my-file file
                         'my-line line
                         'my-col col)))))))


;;;; ---------------------------------------------------------------
;;;; Display table
;;;; ---------------------------------------------------------------

(defun my--llm-vterm-setup-display-table ()
  "Replace U+23FA (⏺) with ✽ to prevent line-height fluctuation."
  (let ((dt (or buffer-display-table
               (make-display-table))))
    (aset dt #x23fa [?✽])
    (setq-local buffer-display-table dt)))


;;;; ---------------------------------------------------------------
;;;; Resize optimization
;;;; ---------------------------------------------------------------

(defvar-local my--vterm-cached-size nil
  "Cached (WIDTH . HEIGHT) last reported to the pty for this buffer.
Used to suppress a resize signal only when nothing changed.")

(defun my--vterm-resize-advice (orig-fn &rest args)
  "Around advice for `vterm--window-adjust-process-window-size'.
Forward the resize whenever the width OR height changed, so a
height-sensitive TUI (such as Claude Code) is never left with a
stale terminal size.  Only a genuine no-op resize (both dimensions
unchanged) is suppressed.

Returning nil skips `set-process-window-size', which is what
updates the kernel pty window size and delivers SIGWINCH; a
height-only change must therefore be forwarded, otherwise the
child process keeps rendering to the old row count and misplaces
its cursor and input line."
  (let* ((result (apply orig-fn args))
         (buf    (current-buffer))
         (cached (buffer-local-value 'my--vterm-cached-size buf)))
    (cond
     ;; No dimensions — pass through.
     ((null result) result)
     ;; Nothing changed — suppress the redundant resize.
     ((equal result cached) nil)
     ;; Width or height changed — update cache and pass through.
     (t
      (with-current-buffer buf (setq my--vterm-cached-size result))
      result))))


;;;; ---------------------------------------------------------------
;;;; Keybindings
;;;; ---------------------------------------------------------------

(defun my--vterm-send-escape ()
  "Send ESC to the terminal process (maps C-c C-c to Claude's cancel)."
  (interactive)
  (vterm-send-key "<escape>"))

(defun my-vterm-send-C-x ()
  "Forward a literal C-x to the terminal process.
Emacs reserves C-x as its own prefix key, so `vterm-mode-map'
never forwards it (see `vterm-keymap-exceptions').  Claude Code
needs it as the first key of a chord."
  (interactive)
  (vterm-send "C-x"))

(defcustom my-claude-kill-agents-chord "C-x C-k"
  "Key sequence Claude Code binds to its `chat:killAgents' action.
This is Claude Code's default; change it here to follow a
rebinding made in Claude Code's own keybindings file."
  :type '(restricted-sexp
          :match-alternatives (my--llm-vterm-key-description-p))
  :group 'my-claude-vterm)

(defun my-claude-kill-agents ()
  "Forward Claude Code's kill-background-agents chord.
The chord is `my-claude-kill-agents-chord'.  It is unreachable
otherwise: Emacs consumes its leading C-x as a prefix and then
waits for the rest of its own key sequence."
  (interactive)
  (vterm-send my-claude-kill-agents-chord))

(defun my-vterm-send-next-key ()
  "Forward the next key pressed to the terminal process, whatever it is.
Covers any other key Emacs claims before vterm sees it."
  (interactive)
  (vterm-send-next-key))

(defconst my--llm-vterm-keymap-unset 'unset
  "Marker for a buffer where our keymap has never been installed.
Nil cannot serve: it is the value `current-local-map' returns in
a buffer that has no local map.")

(defvar-local my--llm-vterm-installed-keymap my--llm-vterm-keymap-unset
  "The keymap our last install placed in this buffer.
Identifies the buffers we may reinstall over: one whose local map
is something else now belongs to whoever replaced it.")

(defun my--llm-vterm-keymap-installed-p ()
  "Return non-nil when our keymap is the current buffer's local map."
  (eq (current-local-map) my--llm-vterm-installed-keymap))

(defun my--llm-vterm-unlink-keymap (map ours)
  "Splice the keymap OURS out of MAP's parent chain, for effect only.
Mutates the chain in place.  A package that derives its keymap
from the current local map captures ours as a parent; left there,
a key we no longer bind would keep resolving through that buried
copy, and every later install would lengthen the chain.  Whatever
OURS was built over takes its place.  When OURS is not a keymap,
do nothing."
  (when (keymapp ours)
    (let ((link map))
      (while (keymapp link)
        (if (eq (keymap-parent link) ours)
            (progn
              (set-keymap-parent link (keymap-parent ours))
              (setq link nil))
          (setq link (keymap-parent link)))))))

(defun my--llm-vterm-keymap-base ()
  "Return the local keymap our next install should be built over.
Our own installed keymap is replaced rather than stacked upon, so
what it was built over serves again; any other local map becomes
the new base."
  (if (my--llm-vterm-keymap-installed-p)
      (keymap-parent my--llm-vterm-installed-keymap)
    (current-local-map)))

(defun my--llm-vterm-reinstall-keymaps ()
  "Reinstall our keymap in every buffer that still carries it.
Lets a change to `my-llm-vterm-key-bindings' reach live buffers
instead of waiting for each to be recreated.  A buffer whose
local map has since been replaced is left alone."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (my--llm-vterm-keymap-installed-p)
        (my--llm-vterm-setup-keymap)))))

(defun my--llm-vterm-key-description-p (key)
  "Return non-nil when KEY is a key description Emacs itself would print.
Rejects the empty string, which names no key, and any string `kbd'
misreads, which would otherwise reach the terminal as whatever
those characters happen to mean."
  (and (stringp key)
       (not (string-empty-p key))
       (equal (ignore-errors (key-description (kbd key))) key)))

(defcustom my-llm-vterm-key-bindings
  '(("C-c C-c" . my--vterm-send-escape)
    ("C-c C-x" . my-vterm-send-C-x)
    ("C-c C-k" . my-claude-kill-agents)
    ("C-c C-v" . my-vterm-send-next-key)
    ("C-c C-q" . my-claude-quit)
    ("C-c C-l" . my-claude-transcript)
    ("<f5>"    . compile))
  "Alist of key sequence to command for LLM vterm buffers.
The C-c prefix is available because C-c is itself listed in
`vterm-keymap-exceptions', so vterm leaves it to Emacs."
  :type '(alist :key-type (restricted-sexp
                           :match-alternatives (my--llm-vterm-key-description-p))
                :value-type (restricted-sexp
                             :match-alternatives (commandp)))
  ;; custom-initialize-default keeps :set out of the load path, where
  ;; my--llm-vterm-setup-keymap is not yet defined.
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default symbol value)
         (my--llm-vterm-reinstall-keymaps))
  :group 'my-claude-vterm)

(defun my--llm-vterm-setup-keymap ()
  "Install a sparse keymap with LLM-specific bindings.
Binds every entry of `my-llm-vterm-key-bindings' over whatever
local map is not ours: our own keymap is replaced rather than
stacked upon, and a map installed by anyone else becomes the base
of this install rather than being discarded.  If another package
put our earlier keymap deep in the parent chain of the base, the
install removes it from that chain first."
  (let ((base (my--llm-vterm-keymap-base))
        (map  (make-sparse-keymap)))
    (my--llm-vterm-unlink-keymap base my--llm-vterm-installed-keymap)
    (set-keymap-parent map base)
    (pcase-dolist (`(,key . ,command) my-llm-vterm-key-bindings)
      (define-key map (kbd key) command))
    (setq my--llm-vterm-installed-keymap map)
    (use-local-map map)))


;;;; ---------------------------------------------------------------
;;;; Bell / Notification
;;;; ---------------------------------------------------------------

(defconst my--vterm-notify-delay 3.0
  "Seconds of silence after last BEL before sending a notification.
Claude Code emits BEL frequently during streaming; we only want to
notify when output has actually stopped.")

(defun my--llm-vterm-notify (buf)
  "Schedule a desktop notification for BUF after a quiet period.
Resets the timer on each call so notifications only fire once
output has been idle for `my--vterm-notify-delay' seconds."
  (with-current-buffer buf
    (when my--vterm-notify-timer
      (cancel-timer my--vterm-notify-timer))
    (setq my--vterm-notify-timer
          (run-at-time my--vterm-notify-delay nil
                       #'my--llm-vterm-do-notify buf))))

(defun my--llm-vterm-do-notify (buf)
  "Send a desktop notification if BUF is not visible."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq my--vterm-notify-timer nil))
    (unless (get-buffer-window buf 'visible)
      (start-process "notify" nil "notify-send"
                     "Claude Code"
                     (format "%s: Awaiting input"
                             (buffer-name buf))))))


(provide 'my-claude-vterm)
;;; my-claude-vterm.el ends here
