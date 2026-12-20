---
name: gptel-tool-review
description: Review new or changed GPTel tool definitions (gptel-make-tool or custom wrappers such as my/gptel-defun) in Emacs Lisp files for argument-plist correctness, appropriate :category, :confirm on side-effecting tools, argument validation, and tool registration. Use after adding or editing GPTel tool definitions in any Emacs Lisp repository.
---

# GPTel Tool Review

Goal: check GPTel tool definitions (`gptel-make-tool` or project-specific wrapper macros such as `my/gptel-defun`) against safety and schema conventions, and report concrete gaps without editing files.

## Checklist

1. **Argument plists** — every declared argument in `:args` has `:name`, `:type`, and `:description` (plus `:enum` or `:optional` where appropriate), and each declared `:type` matches how the function body actually uses the argument (for example, flag an argument declared `:type "string"` that is passed to a numeric operation, or vice versa).
2. **`:category`** — every tool declares a `:category` matching its actual domain (for example, buffer management, file operations, project navigation, shell commands, VCS) consistent with the repository's existing categories, rather than missing or misclassified.
3. **`:confirm` on side effects** — any tool that writes or deletes files, modifies buffers, runs shell commands, alters VCS state, or performs other non-read-only effects must set `:confirm t` (or the macro's `:confirm` flag). Pure read-only queries (such as listing buffers or reading a file) do not need `:confirm`; flag only missing confirmation on genuinely side-effecting tools.
4. **Argument validation** — arguments with constrained domains (paths that must exist or stay inside a project, enum-like strings, non-negative integers, existing buffer names) are validated before use (e.g. via `cl-assert` or explicit error checks) rather than trusted blindly.
5. **Registration** — the defined tool is actually registered where GPTel uses it (for example, added to `gptel-tools`, a preset, or a buffer-local tool list per the repository's pattern). Flag a defined tool that is never registered as dead code.

## Process

1. Identify the code in scope: read the named tool definition(s) or file(s), or inspect `git diff` for pending `.el` changes defining GPTel tools if none were named.
2. Walk the checklist against each tool definition in scope. For each gap, record `file:line`, the tool name, the violated checklist item, the concrete gap, and a specific proposed fix.
3. Do not modify files during review. Return findings grouped by tool, or state plainly if no violations were found.
