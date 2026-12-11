;;; test-my-agent-shell.el --- ERT tests for my-agent-shell.el -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests for the connection between agent-shell sessions and the Emacs
;; server.  The tests do not load agent-shell.
;; Run with: emacs --batch -L . -l test-my-agent-shell.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'my-agent-shell)

(defvar agent-shell-anthropic-claude-environment)
(defvar agent-shell--state)

;;; --- Helpers ---

(defconst test-my-agent-shell--seed "test-my-agent-shell"
  "Seed of the random cases, so that a failure repeats.")

(defconst test-my-agent-shell--cases 200
  "Number of random cases for each property.")

(defmacro test-my-agent-shell--for-random-cases (bindings &rest body)
  "Run BODY for each random case, with BINDINGS as in `let*'."
  (declare (indent 1))
  `(progn
     (random test-my-agent-shell--seed)
     (dotimes (_ test-my-agent-shell--cases)
       (let* ,bindings ,@body))))

(defmacro test-my-agent-shell--with-process (var &rest body)
  "Run BODY with VAR bound to a sleep process that has no buffer."
  (declare (indent 1))
  `(let ((,var (make-process :name "test-agent" :noquery t
                             :command '("sleep" "60"))))
     (unwind-protect (progn ,@body)
       (delete-process ,var))))

(defmacro test-my-agent-shell--with-buffer (var &rest body)
  "Run BODY with VAR bound to a new buffer.  Kill the buffer after BODY."
  (declare (indent 1))
  `(let ((,var (generate-new-buffer " *test-agent-shell*")))
     (unwind-protect (progn ,@body)
       (kill-buffer ,var))))

(defmacro test-my-agent-shell--isolated (&rest body)
  "Run BODY with the session providers, load hooks and features isolated."
  (declare (indent 0))
  `(let ((my-claude-session-buffer-alist-functions nil)
         (after-load-alist after-load-alist)
         (features features)
         (agent-shell-anthropic-claude-environment nil))
     ,@body))

(defun test-my-agent-shell--entry-name (entry)
  "Return the variable name of the environment ENTRY."
  (if (consp entry) (car entry) (car (split-string entry "="))))

(defun test-my-agent-shell--random-environment ()
  "Return a random environment list in both forms that agent-shell accepts."
  (cl-loop repeat (random 5)
           for name = (seq-random-elt '("EMACS_SOCKET_NAME" "OTHER" "PATH"))
           collect (if (zerop (random 2))
                       (format "%s=%d" name (random 10))
                     (cons name #'ignore))))

;;; --- my--agent-shell-socket-variable ---

(ert-deftest my-agent-shell-socket-variable-name ()
  "The variable is the one that emacsclient reads."
  (should (equal (car (my--agent-shell-socket-variable))
                 "EMACS_SOCKET_NAME")))

(ert-deftest my-agent-shell-socket-variable-value-is-server-name ()
  "The value is the name of the server, read when the agent starts."
  (cl-letf (((symbol-function 'my-claude-ensure-server)
             (lambda () "claude-test-1")))
    (should (equal (funcall (cdr (my--agent-shell-socket-variable)))
                   "claude-test-1"))))

(ert-deftest my-agent-shell-socket-variable-deferred ()
  "The server does not start until the agent starts."
  (let ((started nil))
    (cl-letf (((symbol-function 'my-claude-ensure-server)
               (lambda () (setq started t) "claude-test-1")))
      (my--agent-shell-socket-variable)
      (should-not started))))

;;; --- my--agent-shell-add-socket-variable ---

(ert-deftest my-agent-shell-add-socket-variable-laws ()
  "The call keeps all entries, adds at most one, and leaves one socket entry.
A second call changes nothing."
  (test-my-agent-shell--for-random-cases
      ((initial (test-my-agent-shell--random-environment))
       (agent-shell-anthropic-claude-environment (copy-sequence initial))
       (once  (progn (my--agent-shell-add-socket-variable)
                     agent-shell-anthropic-claude-environment))
       (twice (progn (my--agent-shell-add-socket-variable)
                     agent-shell-anthropic-claude-environment)))
    (should (equal once twice))
    (should (or (equal once initial) (equal (cdr once) initial)))
    (should (seq-some (lambda (entry)
                        (equal (test-my-agent-shell--entry-name entry)
                               "EMACS_SOCKET_NAME"))
                      once))
    (when (seq-some (lambda (entry)
                      (equal (test-my-agent-shell--entry-name entry)
                             "EMACS_SOCKET_NAME"))
                    initial)
      (should (equal once initial)))))

;;; --- my--agent-shell-pid-buffer-alist ---

(ert-deftest my-agent-shell-pid-buffer-alist-laws ()
  "The alist pairs the PID of each live agent process with its buffer.
Buffers keep their order.  A buffer with no process or with a stopped
process has no entry."
  (let (dead)
    (test-my-agent-shell--with-process stopped
      (setq dead stopped))
    (test-my-agent-shell--with-process live
      (test-my-agent-shell--for-random-cases
          ((buffers   (cl-loop for i below (random 6)
                               collect (intern (format "buffer-%d" i))))
           (processes (mapcar (lambda (_) (seq-random-elt (list nil live dead)))
                              buffers))
           (process-fn (lambda (buffer)
                         (nth (seq-position buffers buffer) processes))))
        (should (equal (my--agent-shell-pid-buffer-alist buffers process-fn)
                       (cl-loop for buffer in buffers
                                for process in processes
                                when (eq process live)
                                collect (cons (process-id live) buffer))))))))

;;; --- my--agent-shell-buffer-process ---

(ert-deftest my-agent-shell-buffer-process-reads-client-process ()
  "The agent process is the :process of the :client of the shell state."
  (test-my-agent-shell--with-buffer buffer
    (with-current-buffer buffer
      (setq-local agent-shell--state
                  (list (cons :client (list (cons :process 'the-process))))))
    (should (eq (my--agent-shell-buffer-process buffer) 'the-process))))

(ert-deftest my-agent-shell-buffer-process-no-client ()
  "A shell with no client has no agent process."
  (test-my-agent-shell--with-buffer buffer
    (with-current-buffer buffer
      (setq-local agent-shell--state (list (cons :client nil))))
    (should-not (my--agent-shell-buffer-process buffer))))

(ert-deftest my-agent-shell-buffer-process-no-state ()
  "A buffer with no shell state has no agent process."
  (test-my-agent-shell--with-buffer buffer
    (should-not (my--agent-shell-buffer-process buffer))))

;;; --- my--agent-shell-session-buffer-alist ---

(ert-deftest my-agent-shell-session-buffer-alist-without-agent-shell ()
  "When agent-shell is not loaded, no buffer is an agent-shell session."
  (skip-unless (not (fboundp 'agent-shell-buffers)))
  (should-not (my--agent-shell-session-buffer-alist)))

;;; --- my-agent-shell-setup ---

(ert-deftest my-agent-shell-setup-adds-socket-variable-when-loaded ()
  "When agent-shell-anthropic loads, the agent environment has the socket."
  (test-my-agent-shell--isolated
    (my-agent-shell-setup)
    (should-not agent-shell-anthropic-claude-environment)
    (provide 'agent-shell-anthropic)
    (should (equal (mapcar #'test-my-agent-shell--entry-name
                           agent-shell-anthropic-claude-environment)
                   '("EMACS_SOCKET_NAME")))))

;;; --- Integration with the session lookup ---

(defmacro test-my-agent-shell--with-shell (buffer process &rest body)
  "Run BODY with BUFFER as a stub agent-shell buffer whose agent is PROCESS."
  (declare (indent 2))
  `(test-my-agent-shell--with-buffer ,buffer
     (test-my-agent-shell--with-process ,process
       (with-current-buffer ,buffer
         (setq-local agent-shell--state
                     (list (cons :client (list (cons :process ,process))))))
       (cl-letf (((symbol-function 'agent-shell-buffers)
                  (lambda () (list ,buffer))))
         ,@body))))

(ert-deftest my-agent-shell-session-lookup-finds-shell-buffer-of-child ()
  "The lookup finds the agent-shell buffer from a child of the agent."
  (test-my-agent-shell--isolated
    (test-my-agent-shell--with-shell buffer process
      (let ((child 999999999))
        (cl-letf (((symbol-function 'my--claude-process-parent-pid)
                   (lambda (pid) (when (eql pid child) (process-id process)))))
          (my-agent-shell-setup)
          (should (eq (my-claude-session-buffer child) buffer)))))))

(ert-deftest my-agent-shell-setup-twice-keeps-lookup ()
  "After two calls of the setup, the lookup finds the agent-shell buffer."
  (test-my-agent-shell--isolated
    (test-my-agent-shell--with-shell buffer process
      (my-agent-shell-setup)
      (my-agent-shell-setup)
      (should (eq (my-claude-session-buffer (process-id process)) buffer)))))

(provide 'test-my-agent-shell)
;;; test-my-agent-shell.el ends here
