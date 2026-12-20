---
name: reload-elisp
description: After editing or creating an Emacs Lisp (.el) file, load-file it into the user's live Emacs session via emacsclient so the change takes effect without manual reloading. Use as a post-condition after editing .el files in any Emacs Lisp repository when EMACS_SOCKET_NAME is set, or whenever the user asks to reload an elisp file.
---

# Reload edited Elisp into the live Emacs session

Goal: make an on-disk edit to a `.el` file take effect in the user's running Emacs immediately, without the user having to switch to Emacs and reload it manually.

## When this applies

Applies after editing or writing any `.el` file whenever the `EMACS_SOCKET_NAME` environment variable is set (meaning a live Emacs server is attached to this session). If `EMACS_SOCKET_NAME` is unset or empty, skip this skill — there is no live session to reload into.

Skip reloading test-only files (e.g. `test-*.el` or `*-test.el`) unless the user explicitly asks to load them into the live session.

## Steps

1. Confirm `EMACS_SOCKET_NAME` is set: `echo "$EMACS_SOCKET_NAME"`. If empty, stop — do not attempt `emacsclient`.
2. Load the edited source file into the running session:
   ```sh
   emacsclient -s "$EMACS_SOCKET_NAME" --eval '(load-file "/absolute/path/to/file.el")'
   ```
   Always pass the absolute path (not a path relative to the shell's working directory), and include the `.el` extension so Emacs loads the edited source rather than a stale `.elc` byte-compiled file.
3. If the edit changed a `defcustom`, `defvar`, or buffer-local state that only takes effect in newly created buffers (or when a mode is re-enabled), also update the relevant live buffer(s) if appropriate, e.g.:
   ```sh
   emacsclient -s "$EMACS_SOCKET_NAME" --eval '(with-current-buffer "buffer-name" (setq-local var value))'
   ```
   Do this only when the change specifically requires it — most `defun` reloads take effect through `load-file` alone.
4. If `emacsclient` reports an error (an `(error ...)` return or a non-zero exit), report the raw error to the user rather than retrying blindly — a load error usually indicates a syntax issue or unresolved dependency that reloading again will not fix.
5. Do not treat a clean reload as proof that the broader task is complete. Reloading confirms the file loads without error, not that the intended behavior is correct — run the repository's ERT suite (see the `run-ert` skill) to verify behavior when appropriate.
