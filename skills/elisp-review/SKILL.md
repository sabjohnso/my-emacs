---
name: elisp-review
description: Review new or changed Emacs Lisp (.el) files against Elisp engineering conventions (lexical binding, consistent package/module namespace prefix, idiomatic cl-lib/seq usage, package and hook conventions, byte-compilation hygiene) and clean design/testing principles (modularity, interface boundaries, isolated side effects, ERT test coverage), reporting concrete violations with file:line. Use after editing .el files or when reviewing Emacs Lisp code in any Emacs repository.
---

# Elisp Review

Goal: check Emacs Lisp files or pending changes against Elisp engineering conventions and clean-design/testing principles, and report concrete violations without editing files.

## Elisp conventions checklist

1. **Lexical binding** — every `.el` file should declare `lexical-binding: t` in its first-line file-local variable header (e.g. `;;; foo.el --- Summary -*- lexical-binding: t -*-` or `;;; -*- lexical-binding: t; -*-`). Flag any `.el` file missing it.
2. **Namespace prefix** — top-level `defun`, `defvar`, `defcustom`, `defmacro`, and `cl-defstruct` definitions should follow the repository's or file's established namespace prefix (e.g. `<package>-`, `my-`, or `my/`). Flag a new top-level symbol that breaks the file's prefix convention without a clear reason (such as a `use-package` keyword, advice on an external symbol, or a required entry point).
3. **Idiomatic standard library usage** — where the repository uses `cl-lib` or `seq` (`cl-loop`, `cl-defun`, `cl-assert`, `seq-some`, etc.), flag convoluted hand-rolled equivalents (manual pointer loops, ad hoc argument guards) where a standard declarative form is clearer.
4. **Package and hook conventions** (for init/configuration files):
   - Follow the repository's `use-package` style (such as `:ensure` and `:pin` for non-built-in packages when the repo pins archives).
   - Configure per-language modes via `add-hook` rather than clobbering hook variables with `setq` or enabling language-specific minor modes globally.
5. **Byte-compilation hygiene** — check for forms likely to trigger byte-compiler warnings (undeclared free variables, missing `declare-function` or `defvar` forward declarations, obsolete functions, unused lexical bindings). When the repository has a byte-compilation target (e.g. `make compile`), check whether the file is covered or verify it compiles cleanly.

## Design and testability checklist

Apply sound modular design and test-driven discipline adapted to Elisp:

- **Encapsulation and interface boundaries** — flag functions reaching directly into another module's private/internal state (`--` symbols or undocumented buffer-local structures) when a public interface exists or should be introduced.
- **Separation of concerns and small units** — flag oversized functions or hook `lambda`s mixing unrelated responsibilities (e.g. pure data transformation intertwined with buffer mutation, I/O, or subprocess calls).
- **Isolated side effects** — prefer pure helper functions that accept explicit inputs over implicit reliance on global state or `current-buffer`, keeping side effects at thin boundaries.
- **Test coverage and refactor-friendly tests** — flag new or changed non-trivial behavior with no corresponding `ert-deftest`, or tests tightly coupled to private helpers instead of observable behavior.

## Process

1. Identify the code in scope: read the specified file(s), or inspect `git diff` / `git status` for pending `.el` changes if no files were named.
2. Check any repository-local guidelines (`AGENTS.md`, `GEMINI.md`, or file comments) for intentional conventions or carve-outs on legacy code; respect documented carve-outs rather than re-flagging them.
3. Walk both checklists against the code in scope. For each finding, record `file:line`, the violated convention or principle, a one-sentence description of the concrete issue, and a specific proposed fix.
4. Do not modify files during review. Return findings grouped by convention or principle (most-violated first), or state plainly if no violations were found.
