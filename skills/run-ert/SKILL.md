---
name: run-ert
description: Run an Emacs Lisp repository's ERT (Emacs Lisp Regression Testing) suites — via the project's test runner (Makefile, Cask, Eldev, Eask) when present, or directly via emacs --batch — and interpret pass/fail output. Use whenever Emacs Lisp changes need test verification or when the user asks to run ERT tests.
---

# Run ERT test suites

Goal: execute an Emacs Lisp repository's ERT test suites reliably and report which tests passed or failed with enough detail to act on any failure.

## Steps

1. **Determine scope and project runner:**
   - Check whether the user named a specific test file, test selector, or suite.
   - Look at the repository root for an existing test runner (`Makefile`, `Cask`, `Eldev`, `Eask`, etc.). Prefer the project's own runner (for example `make test` or a per-suite target like `make test-<suite>`) because it already configures load paths, ELPA dependencies, and `load-prefer-newer`.
2. **Fall back to direct `emacs --batch` when no runner covers the requested test:**
   - Discover ERT test files (commonly `test-*.el`, `*-test.el`, or `test/*.el` containing `ert-deftest`). Skip files that contain no `ert-deftest` forms.
   - Run from the repository root with `(setq load-prefer-newer t)` so stale `.elc` byte-compiled files never shadow newer `.el` edits:
     ```sh
     emacs --batch -L . --eval '(setq load-prefer-newer t)' -l <test-file.el> -f ert-run-tests-batch-and-exit
     ```
   - Add extra `-L <dir>` flags (and package initialization if needed) when the tests depend on subdirectories or installed ELPA packages.
   - To run a subset of tests in a file, pass a selector:
     ```sh
     emacs --batch -L . --eval '(setq load-prefer-newer t)' -l <test-file.el> --eval '(ert-run-tests-batch-and-exit "selector-regexp")'
     ```
3. **Read and interpret the output:**
   - ERT prints a summary line (`Ran N tests, M unexpected`) and, for each failure, the test name, failing form, and expected vs. actual values.
   - Distinguish **load/compile errors** (a Lisp error printed before ERT's summary line) from **assertion failures** — a load error means the file failed to load or missed a dependency, not that a test assertion failed.
4. **Report clearly:**
   - State the command run, total passed/failed counts, and for every failure include the specific test name and expected/actual mismatch (or the raw load error).
5. **Do not silence failures:**
   - Do not weaken or modify tests merely to make a failure disappear unless the user asks for that — report the failure so the user can decide whether the test or the implementation should change.
