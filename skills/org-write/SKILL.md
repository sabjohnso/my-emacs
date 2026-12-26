---
name: org-write
description: Write or revise Org-mode documents such as READMEs, guides, design notes, and reports. Use when drafting or editing .org prose, including references to source code and other documents.
---

# Write an Org document

Follow the document's heading hierarchy, wrapping, and naming conventions.
Use Org headings, lists, and source blocks. Preserve existing link targets
when reorganizing text. For plans and issues, follow the applicable
planning skill's rules for entries and properties.

## Align tables for readability

Align every table you create or edit. After the last edit, run
`org-table-align` in Emacs when available. Check that column boundaries
and horizontal separators line up as displayed in Org mode. For cells
with descriptive links, use the width of the visible link text.

## Link every reference

Make every reference to source code or another document in the prose,
lists, and tables a direct Org link. Use the symbol name or a descriptive
phrase as the link text. When quoting code or text, link the attribution
and keep the excerpt intact. Link to a file's beginning only when referring
to the whole file.

Inspect the destination first. Resolve relative paths from the directory
of the Org document being written. Choose a target that will survive
insertions, reordering, and minor edits whenever possible.

- For an Org section, prefer its existing `CUSTOM_ID`, as in
  `[[file:guide.org::#setup][setup instructions]]`. This survives a
  heading rename. Without an ID, use a unique heading such as
  `[[file:guide.org::*Installation][installation steps]]`.
- For code, search for a unique, stable part of the definition, as in
  `[[file:src/parser.el::(defun parse-record (][parse-record]]`.
  Include enough context to distinguish the definition from calls and
  similarly named symbols. For a specific branch, target that branch.
- For other documents, use a section anchor or permalink where available.
  In plain text, use a distinctive phrase such as
  `[[file:NOTES.txt::Supported platforms][supported platforms]]`.
- Use a line number such as `[[file:src/parser.el::42][error branch]]`
  only when there is no reliable anchor or search string.

Before finishing, check each reference from the referring document.
Verify that the link lands on the intended passage or definition, even
when the same name appears elsewhere. If a destination is unavailable,
flag the unresolved reference instead of guessing a target.
