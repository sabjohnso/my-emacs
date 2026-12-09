;;; test-my-claude-transcript.el --- ERT tests for my-claude-transcript -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests for the Claude Code transcript viewer in my-claude-transcript.el.
;; Run with: make test-claude-transcript

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'my-claude-transcript)

;;; --- Helpers ---

(defun test-my-transcript--record (json)
  "Return the record that the JSON line encodes."
  (json-parse-string json :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun test-my-transcript--random-string ()
  "Return a random string of ASCII letters, newlines and multibyte text."
  (apply #'concat
         (cl-loop repeat (random 12)
                  collect (nth (random 5) '("a" "bc" "\n" "é" "→ x")))))

(defun test-my-transcript--random-chunks (string)
  "Cut STRING at random positions and return the list of pieces."
  (let ((pieces nil)
        (start 0))
    (while (< start (length string))
      (let ((end (min (length string) (+ start 1 (random 5)))))
        (push (substring string start end) pieces)
        (setq start end)))
    (nreverse pieces)))

(defconst test-my-transcript--prompt
  "{\"type\":\"user\",\"promptSource\":\"typed\",\"message\":{\"role\":\"user\",\"content\":\"Fix the bug\"}}")

(defconst test-my-transcript--reply
  "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Done.\"}]}}")

(defconst test-my-transcript--tool
  "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"tool_use\",\"name\":\"Bash\",\"input\":{\"command\":\"make test\\nmake all\",\"description\":\"Run the tests\"}}]}}")

;;; --- my-claude-transcript-directory ---

(ert-deftest my-claude-transcript-directory-encodes-path ()
  "Each character that is not a letter or a digit becomes a hyphen."
  (let ((my-claude-transcript-root "/root/projects/"))
    (should (equal (my-claude-transcript-directory "/home/a_b/my.emacs/")
                   "/root/projects/-home-a-b-my-emacs/"))))

(ert-deftest my-claude-transcript-directory-ignores-trailing-slash ()
  "A directory name with and without a final slash gives the same result."
  (let ((my-claude-transcript-root "/root/projects/"))
    (should (equal (my-claude-transcript-directory "/home/sbj/x")
                   (my-claude-transcript-directory "/home/sbj/x/")))))

;;; --- my-claude-transcript-latest-file ---

(ert-deftest my-claude-transcript-latest-file-picks-newest ()
  "The newest .jsonl file is the latest transcript; other files do not count."
  (let ((dir (make-temp-file "transcript" t)))
    (unwind-protect
        (let ((old (expand-file-name "old.jsonl" dir))
              (new (expand-file-name "new.jsonl" dir))
              (other (expand-file-name "other.txt" dir)))
          (dolist (file (list old new other)) (write-region "" nil file))
          (set-file-times old (time-subtract nil 100))
          (set-file-times new (time-subtract nil 50))
          (should (equal (my-claude-transcript-latest-file dir) new)))
      (delete-directory dir t))))

(ert-deftest my-claude-transcript-latest-file-nil-without-transcripts ()
  "A directory that does not exist has no latest transcript."
  (should-not (my-claude-transcript-latest-file "/nonexistent/transcripts/")))

;;; --- my-claude-transcript-entries ---

(ert-deftest my-claude-transcript-entries-typed-prompt ()
  "A prompt that the user typed is a :prompt entry."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record test-my-transcript--prompt))
                 '((:prompt "Fix the bug")))))

(ert-deftest my-claude-transcript-entries-reply-text ()
  "Text from Claude is a :reply entry."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record test-my-transcript--reply))
                 '((:reply "Done.")))))

(ert-deftest my-claude-transcript-entries-tool-use ()
  "A tool call is a :tool entry with the name and a one-line summary."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record test-my-transcript--tool))
                 '((:tool "Bash" "Run the tests")))))

(ert-deftest my-claude-transcript-entries-tool-summary-first-line ()
  "Without a description, the summary is the first line of the command."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record
                   "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\",\"name\":\"Bash\",\"input\":{\"command\":\"ls\\npwd\"}}]}}"))
                 '((:tool "Bash" "ls")))))

(ert-deftest my-claude-transcript-entries-tool-summary-file-path ()
  "The summary of a file tool is its file path."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record
                   "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"/a/b.el\"}}]}}"))
                 '((:tool "Read" "/a/b.el")))))

(ert-deftest my-claude-transcript-entries-tool-summary-skill ()
  "The summary of a Skill call is the skill name."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record
                   "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"tool_use\",\"name\":\"Skill\",\"input\":{\"skill\":\"run-ert\"}}]}}"))
                 '((:tool "Skill" "run-ert")))))

(ert-deftest my-claude-transcript-entries-ignore-noise ()
  "Records that are not part of the conversation give no entries."
  (dolist (json
           '(;; Thinking, tool results, and records of other types.
             "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"thinking\",\"thinking\":\"hmm\"}]}}"
             "{\"type\":\"user\",\"message\":{\"content\":[{\"type\":\"tool_result\",\"content\":\"out\"}]}}"
             "{\"type\":\"attachment\"}"
             "{\"type\":\"system\",\"content\":\"x\"}"
             ;; Text that the harness, a hook, or a subagent sent.
             "{\"type\":\"user\",\"isMeta\":true,\"message\":{\"content\":\"Stop hook feedback\"}}"
             "{\"type\":\"user\",\"origin\":{\"kind\":\"task-notification\"},\"message\":{\"content\":\"<task-notification>\"}}"
             "{\"type\":\"user\",\"isSidechain\":true,\"message\":{\"content\":\"sub\"}}"
             "{\"type\":\"assistant\",\"isSidechain\":true,\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"sub\"}]}}"
             ;; Local commands such as /exit.
             "{\"type\":\"user\",\"message\":{\"content\":\"<command-name>/exit</command-name>\"}}"
             "{\"type\":\"user\",\"message\":{\"content\":\"<local-command-stdout>bye</local-command-stdout>\"}}"))
    (should-not (my-claude-transcript-entries
                 (test-my-transcript--record json)))))

(ert-deftest my-claude-transcript-entries-human-origin-prompt ()
  "A prompt with a human origin and text blocks is a :prompt entry."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record
                   "{\"type\":\"user\",\"origin\":{\"kind\":\"human\"},\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"Hi\"}]}}"))
                 '((:prompt "Hi")))))

;;; --- my-claude-transcript-render ---

(ert-deftest my-claude-transcript-render-headings ()
  "A heading starts each change of speaker, and only a change."
  (should (equal (my-claude-transcript-render
                  '((:prompt "Q") (:tool "Bash" "ls") (:reply "A"))
                  nil)
                 (cons (concat "\n# You\n\nQ\n"
                               "\n# Claude\n\n> **Bash**: ls\n\nA\n")
                       'claude))))

(ert-deftest my-claude-transcript-render-continues-speaker ()
  "No heading appears when the speaker does not change."
  (should (equal (my-claude-transcript-render '((:reply "More")) 'claude)
                 (cons "\nMore\n" 'claude))))

(ert-deftest my-claude-transcript-render-is-a-fold ()
  "Rendering a list in one call equals rendering its parts one by one."
  (dotimes (_ 200)
    (let* ((entries (cl-loop repeat (random 8)
                             collect (pcase (random 3)
                                       (0 (list :prompt (test-my-transcript--random-string)))
                                       (1 (list :reply (test-my-transcript--random-string)))
                                       (_ (list :tool "T" (test-my-transcript--random-string))))))
           (split (random (1+ (length entries))))
           (first (my-claude-transcript-render (seq-take entries split) nil))
           (second (my-claude-transcript-render (seq-drop entries split)
                                                (cdr first))))
      (should (equal (my-claude-transcript-render entries nil)
                     (cons (concat (car first) (car second))
                           (cdr second)))))))

;;; --- my-claude-transcript-split-lines ---

(ert-deftest my-claude-transcript-split-lines-keeps-partial-line ()
  "Complete lines come out; the text after the last newline stays."
  (should (equal (my-claude-transcript-split-lines "ab" "c\nde\nf")
                 '(("abc" "de") . "f"))))

(ert-deftest my-claude-transcript-split-lines-chunk-invariance ()
  "The lines do not depend on how the input is cut into chunks."
  (dotimes (_ 200)
    (let* ((input (test-my-transcript--random-string))
           (lines nil)
           (pending ""))
      (dolist (chunk (test-my-transcript--random-chunks input))
        (let ((result (my-claude-transcript-split-lines pending chunk)))
          (setq lines (append lines (car result))
                pending (cdr result))))
      (let ((whole (my-claude-transcript-split-lines "" input)))
        (should (equal lines (car whole)))
        (should (equal pending (cdr whole)))))))

;;; --- The viewer buffer ---

(ert-deftest my-claude-transcript-buffer-follows-file ()
  "An update adds the lines that the file got after the last read.
A line that is not complete does not show until its newline arrives."
  (let* ((dir (make-temp-file "transcript" t))
         (file (expand-file-name "s.jsonl" dir))
         (buffer nil))
    (unwind-protect
        (progn
          (write-region (concat test-my-transcript--prompt "\n") nil file)
          (setq buffer (my-claude-transcript-open file))
          (with-current-buffer buffer
            (should buffer-read-only)
            (should (string-match-p "# You\n\nFix the bug" (buffer-string))))
          (let ((half (/ (length test-my-transcript--reply) 2)))
            (write-region (substring test-my-transcript--reply 0 half)
                          nil file t)
            (my-claude-transcript-update buffer)
            (with-current-buffer buffer
              (should-not (string-match-p "Done\\." (buffer-string))))
            (write-region (concat (substring test-my-transcript--reply half)
                                  "\n")
                          nil file t)
            (my-claude-transcript-update buffer)
            (with-current-buffer buffer
              (should (string-match-p "# Claude\n\nDone\\." (buffer-string))))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest my-claude-transcript-buffer-decodes-utf-8 ()
  "Multibyte text in the file shows as text, not as raw bytes."
  (let* ((dir (make-temp-file "transcript" t))
         (file (expand-file-name "s.jsonl" dir))
         (buffer nil))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8))
            (write-region
             "{\"type\":\"user\",\"message\":{\"content\":\"café → ok\"}}\n"
             nil file))
          (setq buffer (my-claude-transcript-open file))
          (with-current-buffer buffer
            (should (string-match-p "café → ok" (buffer-string)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest my-claude-transcript-buffer-skips-bad-json ()
  "A line that is not valid JSON does not stop the lines after it."
  (let* ((dir (make-temp-file "transcript" t))
         (file (expand-file-name "s.jsonl" dir))
         (buffer nil))
    (unwind-protect
        (progn
          (write-region (concat "{bad\n" test-my-transcript--reply "\n")
                        nil file)
          (setq buffer (my-claude-transcript-open file))
          (with-current-buffer buffer
            (should (string-match-p "Done\\." (buffer-string)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest my-claude-transcript-buffer-revert-reads-again ()
  "`revert-buffer' shows the whole file again, with no duplicate text."
  (let* ((dir (make-temp-file "transcript" t))
         (file (expand-file-name "s.jsonl" dir))
         (buffer nil))
    (unwind-protect
        (progn
          (write-region (concat test-my-transcript--prompt "\n") nil file)
          (setq buffer (my-claude-transcript-open file))
          (write-region (concat test-my-transcript--reply "\n") nil file t)
          (with-current-buffer buffer
            (revert-buffer)
            (should (equal (buffer-string)
                           (concat "\n# You\n\nFix the bug\n"
                                   "\n# Claude\n\nDone.\n")))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-directory dir t))))

;;; --- Review findings: robustness and the file watch ---

(defmacro test-my-transcript--with-file (lines &rest body)
  "Write LINES to a temporary transcript, then run BODY.
BODY can use `file' and `buffer'; BODY sets `buffer'."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "transcript" t))
          (file (expand-file-name "s.jsonl" dir))
          (buffer nil))
     (unwind-protect
         (progn
           (write-region (mapconcat (lambda (l) (concat l "\n")) ,lines "")
                         nil file)
           ,@body)
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (delete-directory dir t))))

(defun test-my-transcript--watch-count ()
  "Return the number of active file-notify watches."
  (hash-table-count file-notify-descriptors))

(ert-deftest my-claude-transcript-buffer-skips-unknown-shapes ()
  "Valid JSON of an unknown shape does not stop the lines after it."
  (test-my-transcript--with-file
      (list "\"x\"" "7" "{\"type\":\"user\",\"message\":\"x\"}"
            "{\"type\":\"assistant\",\"message\":{\"content\":[\"x\"]}}"
            test-my-transcript--reply)
    (setq buffer (my-claude-transcript-open file))
    (with-current-buffer buffer
      (should (string-match-p "Done\\." (buffer-string))))))

(ert-deftest my-claude-transcript-buffer-reads-again-after-truncation ()
  "When the file gets smaller, the buffer shows the new file from its start."
  (test-my-transcript--with-file (list test-my-transcript--prompt
                                       test-my-transcript--reply)
    (setq buffer (my-claude-transcript-open file))
    (write-region (concat test-my-transcript--reply "\n") nil file)
    (my-claude-transcript-update buffer)
    (with-current-buffer buffer
      (should (equal (buffer-string) "\n# Claude\n\nDone.\n")))))

(ert-deftest my-claude-transcript-open-same-file-reuses-buffer ()
  "A second open of the same file returns the same buffer, with no new text."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (let ((text (with-current-buffer buffer (buffer-string))))
      (should (eq (my-claude-transcript-open file) buffer))
      (should (equal (with-current-buffer buffer (buffer-string)) text)))))

(ert-deftest my-claude-transcript-buffer-name-shows-project-and-session ()
  "The buffer name has the project directory and the start of the session id."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (let ((session (expand-file-name "0123456789abcdef.jsonl"
                                     (file-name-directory file))))
      (copy-file file session)
      (setq buffer (my-claude-transcript-open session))
      (should (equal (buffer-name buffer)
                     (format "*Claude transcript: %s 01234567*"
                             (file-name-nondirectory
                              (directory-file-name
                               (file-name-directory file)))))))))

(ert-deftest my-claude-transcript-watch-stops-with-buffer ()
  "Killing the buffer removes its file watch."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (let ((before (test-my-transcript--watch-count)))
      (setq buffer (my-claude-transcript-open file))
      (should (= (test-my-transcript--watch-count) (1+ before)))
      (kill-buffer buffer)
      (should (= (test-my-transcript--watch-count) before)))))

(ert-deftest my-claude-transcript-watch-stops-on-major-mode-change ()
  "A change of the major mode removes the file watch."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (let ((before (test-my-transcript--watch-count)))
      (setq buffer (my-claude-transcript-open file))
      (with-current-buffer buffer (fundamental-mode))
      (should (= (test-my-transcript--watch-count) before)))))

(ert-deftest my-claude-transcript-watch-not-leaked-on-other-file ()
  "Opening another file in a buffer of the same name keeps one watch."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (let* ((before (test-my-transcript--watch-count))
           (dir2 (make-temp-file "transcript" t))
           (file2 (expand-file-name
                   (file-name-nondirectory file)
                   (expand-file-name (file-name-nondirectory
                                      (directory-file-name
                                       (file-name-directory file)))
                                     dir2))))
      (unwind-protect
          (progn
            (make-directory (file-name-directory file2))
            (copy-file file file2)
            (setq buffer (my-claude-transcript-open file))
            (should (eq (my-claude-transcript-open file2) buffer))
            (should (= (test-my-transcript--watch-count) (1+ before))))
        (delete-directory dir2 t)))))

(ert-deftest my-claude-transcript-watch-updates-buffer ()
  "The buffer shows a line that Claude adds, with no explicit update."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (write-region (concat test-my-transcript--reply "\n") nil file t)
    (with-timeout (5 nil)
      (while (not (with-current-buffer buffer
                    (string-match-p "Done\\." (buffer-string))))
        ;; In batch mode, only `read-event' delivers file-notify events.
        (read-event nil nil 0.05)))
    (with-current-buffer buffer
      (should (string-match-p "Done\\." (buffer-string))))))

(ert-deftest my-claude-transcript-window-at-end-follows ()
  "A window at the end of the buffer moves to the new end after an update."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (set-window-buffer (selected-window) buffer)
    (set-window-point (selected-window) (with-current-buffer buffer (point-max)))
    (write-region (concat test-my-transcript--reply "\n") nil file t)
    (my-claude-transcript-update buffer)
    (should (= (window-point (selected-window))
               (with-current-buffer buffer (point-max))))))

(ert-deftest my-claude-transcript-window-before-end-stays ()
  "A window that shows an earlier part of the buffer does not move."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (set-window-buffer (selected-window) buffer)
    (set-window-point (selected-window) 1)
    (write-region (concat test-my-transcript--reply "\n") nil file t)
    (my-claude-transcript-update buffer)
    (should (= (window-point (selected-window)) 1))))

(ert-deftest my-claude-transcript-buffer-uses-markdown-view ()
  "The buffer uses the Markdown view mode when markdown-mode is available."
  (skip-unless (require 'markdown-mode nil t))
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (should (eq (buffer-local-value 'major-mode buffer) 'gfm-view-mode))))

;;; --- Line wrap ---

(ert-deftest my-claude-transcript-buffer-wraps-at-words ()
  "Long lines wrap at word boundaries; they are not cut off."
  (test-my-transcript--with-file (list test-my-transcript--prompt)
    (setq buffer (my-claude-transcript-open file))
    (with-current-buffer buffer
      (should word-wrap)
      (should-not truncate-lines))))

(ert-deftest my-claude-transcript-buffer-indents-continuation-lines ()
  "A continuation line of a list item gets the indent of the item text."
  (test-my-transcript--with-file
      (list "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"- one two three\"}]}}")
    (setq buffer (my-claude-transcript-open file))
    (with-current-buffer buffer
      (jit-lock-fontify-now)
      (goto-char (point-min))
      (search-forward "two")
      (should (equal (get-text-property (point) 'wrap-prefix) "  ")))))

;;; --- The command ---

(ert-deftest my-claude-transcript-command-opens-newest ()
  "The command shows the newest transcript of `default-directory'."
  (let* ((root (make-temp-file "projects" t))
         (my-claude-transcript-root root)
         (default-directory "/home/user/project/")
         (dir (my-claude-transcript-directory default-directory))
         (file (expand-file-name "s.jsonl" dir)))
    (unwind-protect
        (progn
          (make-directory dir t)
          (write-region (concat test-my-transcript--prompt "\n") nil file)
          (call-interactively #'my-claude-transcript)
          (should (equal (with-current-buffer (window-buffer) (buffer-string))
                         "\n# You\n\nFix the bug\n"))
          (kill-buffer (window-buffer)))
      (delete-directory root t))))

(ert-deftest my-claude-transcript-command-errors-without-transcript ()
  "The command signals a user error when the directory has no transcript."
  (let ((my-claude-transcript-root "/nonexistent/projects/")
        (current-prefix-arg nil))
    (should-error (call-interactively #'my-claude-transcript)
                  :type 'user-error)))

;;; --- More entry shapes ---

(ert-deftest my-claude-transcript-entries-string-reply ()
  "Assistant content that is a string is a :reply entry."
  (should (equal (my-claude-transcript-entries
                  (test-my-transcript--record
                   "{\"type\":\"assistant\",\"message\":{\"content\":\"Hi\"}}"))
                 '((:reply "Hi")))))

(ert-deftest my-claude-transcript-entries-tool-summary-keys ()
  "pattern, url, and query summarize a tool; with no known key, it is empty."
  (dolist (example '(("pattern" "a.*b") ("url" "https://x") ("query" "q")
                  ("other" "")))
    (should (equal (my-claude-transcript-entries
                    (let ((input (list (cons (intern (car example))
                                             (if (equal (car example) "other")
                                                 "z"
                                               (cadr example))))))
                      `((type . "assistant")
                        (message
                         (content ((type . "tool_use") (name . "T")
                                   (input . ,input)))))))
                   `((:tool "T" ,(cadr example)))))))

;;; --- Laws ---

(defun test-my-transcript--random-entries ()
  "Return a random list of entries with text that has no `#'."
  (cl-loop repeat (random 8)
           collect (pcase (random 3)
                     (0 (list :prompt (test-my-transcript--random-string)))
                     (1 (list :reply (test-my-transcript--random-string)))
                     (_ (list :tool "T" (test-my-transcript--random-string))))))

(defun test-my-transcript--count (needle text)
  "Return the number of times NEEDLE occurs in TEXT."
  (let ((count 0) (start 0))
    (while (string-search needle text start)
      (setq count (1+ count)
            start (+ (string-search needle text start) (length needle))))
    count))

(ert-deftest my-claude-transcript-split-lines-loses-no-text ()
  "The lines, each with its newline, followed by the remainder, are the input.
The remainder has no newline."
  (dotimes (_ 200)
    (let* ((pending (replace-regexp-in-string
                     "\n" "" (test-my-transcript--random-string)))
           (chunk (test-my-transcript--random-string))
           (result (my-claude-transcript-split-lines pending chunk)))
      (should (equal (concat (mapconcat (lambda (l) (concat l "\n"))
                                        (car result) "")
                             (cdr result))
                     (concat pending chunk)))
      (should-not (string-search "\n" (cdr result))))))

(ert-deftest my-claude-transcript-render-heading-at-each-change ()
  "One heading for each change of speaker, the text in order, and the last
speaker as the result."
  (dotimes (_ 200)
    (let* ((entries (test-my-transcript--random-entries))
           (start (nth (random 3) '(nil you claude)))
           (speakers (mapcar (lambda (e) (if (eq (car e) :prompt) 'you 'claude))
                             entries))
           (changes (cl-loop for previous in (cons start speakers)
                             for next in speakers
                             count (not (eq previous next))))
           (result (my-claude-transcript-render entries start))
           (text (car result)))
      (should (= (+ (test-my-transcript--count "\n# You\n\n" text)
                    (test-my-transcript--count "\n# Claude\n\n" text))
                 changes))
      (should (eq (cdr result) (if speakers (car (last speakers)) start)))
      (let ((position 0))
        (dolist (entry entries)
          (let ((found (string-search (car (last entry)) text position)))
            (should found)
            (setq position (+ found (length (car (last entry)))))))))))

(ert-deftest my-claude-transcript-tool-summary-is-first-line ()
  "The summary is one line: the first line of the first known key's value."
  (dotimes (_ 200)
    (let* ((keys '(description command file_path pattern url query skill))
           (input (cl-loop for key in keys
                           when (zerop (random 2))
                           collect (cons key (test-my-transcript--random-string))))
           (first-value (seq-some (lambda (key) (alist-get key input)) keys))
           (summary (nth 2 (car (my-claude-transcript-entries
                                 `((type . "assistant")
                                   (message
                                    (content ((type . "tool_use") (name . "T")
                                              (input . ,input))))))))))
      (should-not (string-search "\n" summary))
      (should (string-prefix-p summary (or first-value ""))))))

(defun test-my-transcript--random-line ()
  "Return a random transcript record as one line of UTF-8 bytes."
  (let* ((text (test-my-transcript--random-string))
         (record
          (pcase (random 3)
            (0 `((type . "user") (message (content . ,text))))
            (1 `((type . "assistant")
                 (message (content . [((type . "text") (text . ,text))]))))
            (_ `((type . "assistant")
                 (message (content . [((type . "tool_use") (name . "Bash")
                                       (input (command . ,text)))]))))))
         (json (json-serialize record)))
    (concat (if (multibyte-string-p json) (encode-coding-string json 'utf-8) json)
            "\n")))

(ert-deftest my-claude-transcript-updates-equal-full-read ()
  "Updates after random byte chunks give the same text as one full read."
  (dotimes (_ 30)
    (test-my-transcript--with-file nil
      (setq buffer (my-claude-transcript-open file))
      (let ((bytes (apply #'concat (cl-loop repeat (random 6)
                                            collect (test-my-transcript--random-line))))
            (coding-system-for-write 'no-conversion))
        (dolist (chunk (test-my-transcript--random-chunks bytes))
          (write-region chunk nil file t)
          (my-claude-transcript-update buffer))
        (with-current-buffer buffer
          (let ((followed (buffer-string)))
            (revert-buffer)
            (should (equal followed (buffer-string)))))))))

(provide 'test-my-claude-transcript)

;;; test-my-claude-transcript.el ends here
