;;; my-agent-shell.el --- Connect agent-shell sessions to the Emacs server -*- lexical-binding: t -*-

;;; Commentary:
;;
;; A Claude Code session in agent-shell must find the Emacs server of
;; this session, as a session in vterm does:
;; - The agent gets EMACS_SOCKET_NAME, so emacsclient finds the server.
;; - The session lookup of my-claude-vterm.el finds the agent-shell
;;   buffer from the PID of a shell of the agent.
;;
;; Call `my-agent-shell-setup' once at startup.  This module does not
;; load agent-shell.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'my-claude-vterm)

(defvar agent-shell-anthropic-claude-environment)
(defvar agent-shell--state)
(declare-function agent-shell-buffers "agent-shell")

(defun my-agent-shell-setup ()
  "Connect agent-shell sessions to the Emacs server.
It is safe to call this function more than one time."
  (add-hook 'my-claude-session-buffer-alist-functions
            #'my--agent-shell-session-buffer-alist t)
  (with-eval-after-load 'agent-shell-anthropic
    (my--agent-shell-add-socket-variable)))

;;;; Environment of the agent

(defun my--agent-shell-add-socket-variable ()
  "Add the socket variable to `agent-shell-anthropic-claude-environment'.
Do nothing when the list already has the variable, so that a value
that the user set stays."
  (let ((variable (my--agent-shell-socket-variable)))
    (unless (seq-some (lambda (entry)
                        (equal (my--agent-shell-entry-name entry)
                               (car variable)))
                      agent-shell-anthropic-claude-environment)
      (push variable agent-shell-anthropic-claude-environment))))

(defun my--agent-shell-entry-name (entry)
  "Return the variable name of the agent environment ENTRY.
ENTRY is a \"NAME=VALUE\" string or a (NAME . FUNCTION) cons, the two
forms of `agent-shell-make-environment-variables'."
  (if (consp entry)
      (car entry)
    (car (split-string entry "="))))

(defun my--agent-shell-socket-variable ()
  "Return the EMACS_SOCKET_NAME entry for the agent environment.
The value is a function, so agent-shell starts the server and reads
its name only when an agent starts."
  (cons "EMACS_SOCKET_NAME" #'my-claude-ensure-server))

;;;; Session lookup

(defun my--agent-shell-session-buffer-alist ()
  "Return an alist from the PID of each agent to its agent-shell buffer.
Return nil when agent-shell is not loaded."
  (when (fboundp 'agent-shell-buffers)
    (my--agent-shell-pid-buffer-alist (agent-shell-buffers)
                                      #'my--agent-shell-buffer-process)))

(defun my--agent-shell-pid-buffer-alist (buffers process-fn)
  "Return an alist from the PID of the agent of each of BUFFERS to it.
PROCESS-FN takes a buffer and returns its agent process or nil.
Skip a buffer whose agent process is not live."
  (cl-loop for buffer in buffers
           for process = (funcall process-fn buffer)
           when (and process (process-live-p process))
           collect (cons (process-id process) buffer)))

;; agent-shell and acp have no public function that gives the agent
;; process of a shell.  This function is the only code that reads their
;; private data: the buffer-local `agent-shell--state' of agent-shell,
;; and the :process key of the acp client.  Checked against
;; agent-shell-20261211.1503 and acp-20261211.602.  After an upgrade of
;; these packages, examine this function again.
(defun my--agent-shell-buffer-process (buffer)
  "Return the agent process of the agent-shell BUFFER, or nil."
  (when (local-variable-p 'agent-shell--state buffer)
    (map-nested-elt (buffer-local-value 'agent-shell--state buffer)
                    '(:client :process))))

(provide 'my-agent-shell)
;;; my-agent-shell.el ends here
