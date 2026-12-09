;;; my-claude-transcript.el --- Follow a Claude Code session transcript -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Claude Code writes each session to a JSON Lines file in
;; ~/.claude/projects/<encoded-directory>/<session-id>.jsonl.  The
;; command `my-claude-transcript' shows that file as Markdown in a
;; read-only buffer, and it adds new text when Claude writes to the
;; file.
;;
;; The buffer is normal Emacs text.  Changes to the terminal renderer
;; of Claude Code have no effect on it, and you can scroll back,
;; search, and fold it.  The buffer shows only your prompts, the text
;; of Claude, and one line for each tool call.  It does not show
;; thinking, tool output, hook feedback, or status records.
;;
;; Limits:
;; - The JSON Lines format has no documentation.  If Claude Code
;;   changes it, records that this module does not know give no text.
;; - The module finds the transcript directory on the local machine
;;   only.  For a remote directory, use C-u M-x my-claude-transcript
;;   and select the file.
;; - The buffer follows one file.  After /clear or a new session, run
;;   the command again.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'seq)
(require 'visual-wrap)

(defgroup my-claude-transcript nil
  "Show Claude Code session transcripts."
  :group 'tools)

(defcustom my-claude-transcript-root "~/.claude/projects/"
  "The directory where Claude Code keeps one directory for each project."
  :type 'directory)

;;; --- The command ---

;;;###autoload
(defun my-claude-transcript (file)
  "Show the Claude Code transcript FILE and follow it.
Interactively, FILE is the newest transcript of `default-directory'.
With a prefix argument, select the file."
  (interactive (list (my-claude-transcript--read-file current-prefix-arg)))
  (pop-to-buffer (my-claude-transcript-open file)))

(defun my-claude-transcript--read-file (select)
  "Return the transcript file for `default-directory'.
When SELECT is non-nil, ask the user for the file."
  (let ((directory (my-claude-transcript-directory default-directory)))
    (if select
        (read-file-name "Transcript: " directory nil t)
      (or (my-claude-transcript-latest-file directory)
          (user-error "No Claude Code transcript in %s" directory)))))

;;; --- The viewer buffer ---

(defvar-local my-claude-transcript--file nil
  "The transcript file that this buffer shows.")

(defvar-local my-claude-transcript--offset 0
  "The number of bytes of the file that this buffer has read.")

(defvar-local my-claude-transcript--pending ""
  "The bytes after the last newline that this buffer has read.")

(defvar-local my-claude-transcript--speaker nil
  "The speaker of the last text in the buffer: `you', `claude', or nil.")

(defvar-local my-claude-transcript--watch nil
  "The file-notify descriptor that follows the file, or nil.")

(defun my-claude-transcript-open (file)
  "Return a buffer that shows the transcript FILE and follows it.
If a buffer already shows FILE, return that buffer."
  (let* ((file (expand-file-name file))
         (buffer (get-buffer-create (my-claude-transcript--buffer-name file))))
    (with-current-buffer buffer
      (unless (equal my-claude-transcript--file file)
        (my-claude-transcript-follow-mode -1)
        (my-claude-transcript--set-up-view)
        (setq-local my-claude-transcript--file file)
        (my-claude-transcript--revert)
        (my-claude-transcript-follow-mode 1)))
    buffer))

(defun my-claude-transcript-update (buffer)
  "Add to BUFFER the complete lines that its file got since the last read.
If the file is now smaller than the part already read, show the file
again from its start."
  (with-current-buffer buffer
    (if (< (my-claude-transcript--file-size my-claude-transcript--file)
           my-claude-transcript--offset)
        (my-claude-transcript--revert)
      (my-claude-transcript--add-new-lines))))

(defun my-claude-transcript--add-new-lines ()
  "Add the complete lines after the part of the file already read."
  (let* ((chunk (my-claude-transcript--read-bytes
                 my-claude-transcript--file my-claude-transcript--offset))
         (split (my-claude-transcript-split-lines
                 my-claude-transcript--pending chunk))
         (rendered (my-claude-transcript-render
                    (mapcan #'my-claude-transcript--line-entries (car split))
                    my-claude-transcript--speaker)))
    (setq my-claude-transcript--offset (+ my-claude-transcript--offset
                                          (length chunk))
          my-claude-transcript--pending (cdr split)
          my-claude-transcript--speaker (cdr rendered))
    (my-claude-transcript--append (car rendered))))

(defun my-claude-transcript--buffer-name (file)
  "Return the name of the buffer that shows FILE."
  (format "*Claude transcript: %s %s*"
          (file-name-nondirectory
           (directory-file-name (file-name-directory file)))
          (substring (file-name-base file) 0
                     (min 8 (length (file-name-base file))))))

(defun my-claude-transcript--set-up-view ()
  "Make the current buffer a read-only Markdown view with word wrap.
The wrap comes after the major mode, because a change of the major
mode turns off the minor modes of the buffer."
  (my-claude-transcript--display-mode)
  (my-claude-transcript--wrap-lines))

(defun my-claude-transcript--display-mode ()
  "Set the major mode of the current buffer to a read-only Markdown view.
Use `special-mode' when markdown-mode is not available."
  (if (fboundp 'gfm-view-mode)
      (gfm-view-mode)
    (special-mode)))

(defun my-claude-transcript--wrap-lines ()
  "Wrap long lines at word boundaries, at the width of the window.
Continuation lines get the indent of the line that they continue, for
example the indent of a list item or a quote.  Emacs does the layout
again when the window width changes, and the buffer text does not
change."
  (visual-line-mode 1)
  (visual-wrap-prefix-mode 1))

(defun my-claude-transcript--revert (&rest _)
  "Show the transcript file of the current buffer again from its start."
  (let ((inhibit-read-only t))
    (erase-buffer))
  (setq my-claude-transcript--offset 0
        my-claude-transcript--pending ""
        my-claude-transcript--speaker nil)
  (my-claude-transcript-update (current-buffer)))

(define-minor-mode my-claude-transcript-follow-mode
  "Update the transcript buffer each time its file changes.
The mode also lets `revert-buffer' show the file again.  A change of
the major mode or a kill of the buffer stops the file watch."
  :lighter " Follow"
  (my-claude-transcript--stop-watch)
  (if my-claude-transcript-follow-mode
      (progn
        (setq-local revert-buffer-function #'my-claude-transcript--revert)
        (add-hook 'kill-buffer-hook #'my-claude-transcript--stop-watch nil t)
        (add-hook 'change-major-mode-hook #'my-claude-transcript--stop-watch
                  nil t)
        (my-claude-transcript--start-watch (current-buffer)))
    (kill-local-variable 'revert-buffer-function)
    (remove-hook 'kill-buffer-hook #'my-claude-transcript--stop-watch t)
    (remove-hook 'change-major-mode-hook #'my-claude-transcript--stop-watch t)))

(defun my-claude-transcript--start-watch (buffer)
  "Update BUFFER each time its file changes."
  (condition-case err
      (setq my-claude-transcript--watch
            (file-notify-add-watch
             my-claude-transcript--file '(change)
             (lambda (_event)
               (when (buffer-live-p buffer)
                 (my-claude-transcript-update buffer)))))
    (file-notify-error
     (message "Cannot follow %s (%s); use M-x revert-buffer to update"
              my-claude-transcript--file (error-message-string err)))))

(defun my-claude-transcript--stop-watch ()
  "Stop the file watch of the current buffer."
  (when my-claude-transcript--watch
    (file-notify-rm-watch my-claude-transcript--watch)
    (setq my-claude-transcript--watch nil)))

(defun my-claude-transcript--append (text)
  "Add TEXT at the end of the current buffer.
A window, or the buffer point, that is at the end stays at the end.
A window that shows an earlier part of the buffer does not move."
  (let ((inhibit-read-only t)
        (followers (seq-filter (lambda (window)
                                 (= (window-point window) (point-max)))
                               (get-buffer-window-list nil nil t)))
        (at-end (= (point) (point-max))))
    (save-excursion
      (goto-char (point-max))
      (insert text))
    (when at-end
      (goto-char (point-max)))
    (dolist (window followers)
      (set-window-point window (point-max)))))

;;; --- File access ---

(defun my-claude-transcript-directory (directory)
  "Return the transcript directory of the project in DIRECTORY.
Claude Code changes each character of the path that is not a letter
or a digit to a hyphen."
  (file-name-as-directory
   (expand-file-name
    (replace-regexp-in-string
     "[^A-Za-z0-9]" "-"
     (directory-file-name (expand-file-name directory)))
    my-claude-transcript-root)))

(defun my-claude-transcript-latest-file (directory)
  "Return the newest .jsonl file in DIRECTORY, or nil if there is none."
  (when (file-directory-p directory)
    (let ((dated (mapcar (lambda (file)
                           (cons file (file-attribute-modification-time
                                       (file-attributes file))))
                         (directory-files directory t "\\.jsonl\\'"))))
      (car (car (sort dated (lambda (a b)
                              (time-less-p (cdr b) (cdr a)))))))))

(defun my-claude-transcript--file-size (file)
  "Return the size of FILE in bytes, or 0 when FILE does not exist."
  (or (file-attribute-size (file-attributes file)) 0))

(defun my-claude-transcript--read-bytes (file offset)
  "Return the bytes of FILE after OFFSET as a unibyte string."
  (let ((size (my-claude-transcript--file-size file)))
    (if (> size offset)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file nil offset size)
          (buffer-string))
      "")))

(defun my-claude-transcript--line-entries (line)
  "Return the entries of the JSON record in the UTF-8 bytes LINE.
Return nil when LINE is not valid JSON or has a shape that this module
does not know.  The format has no documentation, so this function
catches all errors: one bad record must not stop the records after it."
  (condition-case nil
      (my-claude-transcript-entries
       (json-parse-string (decode-coding-string line 'utf-8)
                          :object-type 'alist :array-type 'list
                          :null-object nil :false-object nil))
    (error nil)))

;;; --- Pure functions ---

(defun my-claude-transcript-split-lines (pending chunk)
  "Split PENDING followed by CHUNK into complete lines and a remainder.
Return (LINES . REMAINDER).  LINES are the lines that end with a
newline, without it.  REMAINDER is the text after the last newline."
  (let* ((text (concat pending chunk))
         (end (cl-position ?\n text :from-end t)))
    (if end
        (cons (split-string (substring text 0 end) "\n")
              (substring text (1+ end)))
      (cons nil text))))

(defconst my-claude-transcript--entry-kinds
  `((:prompt you    ,(lambda (text) (concat text "\n")))
    (:reply  claude ,(lambda (text) (concat text "\n")))
    (:tool   claude ,(lambda (name summary)
                       (format "> **%s**: %s\n" name summary))))
  "For each entry kind: its speaker and the function that formats it.
The function gets the elements of the entry after its kind.")

(defconst my-claude-transcript--headings
  '((you . "\n# You\n\n") (claude . "\n# Claude\n\n"))
  "The Markdown heading that starts the text of each speaker.")

(defun my-claude-transcript-render (entries speaker)
  "Return ENTRIES as Markdown, and the speaker after them.
SPEAKER is the speaker of the text before ENTRIES.  A heading starts
the text of each new speaker.  Return (TEXT . LAST-SPEAKER)."
  (let ((state (seq-reduce #'my-claude-transcript--render-entry
                           entries (cons nil speaker))))
    (cons (apply #'concat (reverse (car state))) (cdr state))))

(defun my-claude-transcript--render-entry (state entry)
  "Add ENTRY to STATE, which is (REVERSED-PARTS . SPEAKER)."
  (pcase-let* ((`(,speaker ,formatter)
                (alist-get (car entry) my-claude-transcript--entry-kinds))
               (separator (if (eq speaker (cdr state))
                              "\n"
                            (alist-get speaker my-claude-transcript--headings))))
    (cons (append (list (apply formatter (cdr entry)) separator) (car state))
          speaker)))

(defun my-claude-transcript-entries (record)
  "Return the conversation entries in the transcript RECORD.
RECORD is one parsed JSON line.  An entry is (:prompt TEXT),
\(:reply TEXT), or (:tool NAME SUMMARY).  Records that are not
part of the conversation give nil."
  (let ((content (alist-get 'content (alist-get 'message record))))
    (cond ((my-claude-transcript--hidden-p record) nil)
          ((equal (alist-get 'type record) "user")
           (my-claude-transcript--prompt-entries content))
          ((equal (alist-get 'type record) "assistant")
           (my-claude-transcript--reply-entries content)))))

(defun my-claude-transcript--hidden-p (record)
  "Return non-nil when RECORD did not come from the user or the main agent.
The harness, hooks, and notifications mark their text with isMeta or
with an origin that is not human.  Subagents mark it with isSidechain."
  (let ((origin (alist-get 'origin record)))
    (or (alist-get 'isMeta record)
        (alist-get 'isSidechain record)
        (and origin (not (equal (alist-get 'kind origin) "human"))))))

(defun my-claude-transcript--prompt-entries (content)
  "Return the :prompt entries in the user CONTENT.
CONTENT is a string or a list of blocks.  The wrappers of local
commands such as /exit give no entries."
  (if (stringp content)
      (unless (string-match-p "\\`<\\(local-\\)?command-" content)
        (list (list :prompt content)))
    (cl-loop for block in content
             when (equal (alist-get 'type block) "text")
             collect (list :prompt (alist-get 'text block)))))

(defun my-claude-transcript--reply-entries (content)
  "Return the :reply and :tool entries in the assistant CONTENT."
  (if (stringp content)
      (list (list :reply content))
    (mapcan #'my-claude-transcript--block-entries content)))

(defun my-claude-transcript--block-entries (block)
  "Return the entries of one assistant content BLOCK."
  (pcase (alist-get 'type block)
    ("text" (list (list :reply (alist-get 'text block))))
    ("tool_use" (list (list :tool (alist-get 'name block)
                            (my-claude-transcript--tool-summary
                             (alist-get 'input block)))))))

(defun my-claude-transcript--tool-summary (input)
  "Return a one-line summary of the tool INPUT."
  (let ((text (seq-some (lambda (key)
                          (let ((value (alist-get key input)))
                            (and (stringp value) value)))
                        '(description command file_path pattern url query skill))))
    (car (split-string (or text "") "\n"))))

(provide 'my-claude-transcript)

;;; my-claude-transcript.el ends here
