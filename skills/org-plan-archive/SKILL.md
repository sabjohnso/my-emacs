---
name: org-plan-archive
description: Periodic maintenance — sync ISSUES.org states from PLAN.org, then move every RESOLVED issue into RESOLVED.org and every fully-DONE epic from PLAN.org into COMPLETED.org, rewriting any cross-file links that moved. Use when the user asks to archive completed planning work, or on a periodic cleanup pass over PLAN.org/ISSUES.org.
---

# Archive resolved issues and completed epics

Goal: perform the periodic cleanup pass — move finished work out
of the active `PLAN.org`/`ISSUES.org` files and into their append-only
archives, `COMPLETED.org` and `RESOLVED.org`, without breaking any
`:PLAN-REF:`/`:CLOSES:`/`:BLOCKED-BY:` link in the process.

## Preconditions

All four planning/archive files (`PLAN.org`, `ISSUES.org`, `RESOLVED.org`,
and `COMPLETED.org`) must exist — run `org-plan-init` first if any are missing.

## Steps

1. **Sync first.** Run the same logic as the `org-plan-sync` skill before
   doing anything else, so no issue that's actually done gets left behind
   in `PLANNED` state. Fold its anomaly report (dangling links, canceled-
   but-still-planned issues) into the final report from this skill.

2. **Identify archivable issues.** Every `ISSUES.org` heading now in
   `RESOLVED` state is archivable — there's no further condition to check
   (unlike epics, an issue has no descendants).

3. **Identify archivable epics.** A depth-1 `PLAN.org` heading is archivable
   only if:
   - its own state is `DONE`, **and**
   - every depth-2/depth-3 descendant under it is `DONE` or `CANCELED`
     (mixed terminal states are fine; anything still `TODO`/`IN-PROGRESS`/
     `HELD`/`BLOCKED` blocks the whole epic from archiving), **and**
   - no `CUSTOM_ID` anywhere in that epic's subtree is `:CLOSES:`-ing (or is
     the `:PLAN-REF:` target of) an ISSUES.org heading still in `TRIAGE` or
     `PLANNED` state (check this *after* step 1's sync, using the same
     `grep`-based lookup as `org-plan-sync`).
   An epic that fails any of these is **not** archived this pass — record
   it in the final report with the specific reason (which descendant is
   still open, or which still-active issue references it) rather than
   silently skipping it.

4. **Move the archivable issues.** Cut each qualifying `ISSUES.org` heading
   *and its full subtree* (the `:PROPERTIES:` drawer, the `** Description`
   heading, and the `** Proposed Solutions` subtree if present) and append
   it, in order, to the end of `RESOLVED.org`. The issue keeps its number —
   numbers are never reused, so no renumbering happens on archive.

5. **Move the archivable epics.** Cut each qualifying `PLAN.org` depth-1
   subtree (the epic and all its features/tasks, properties, and body text
   intact) and append it, in order, to the end of `COMPLETED.org`.

6. **Rewrite moved cross-links.** For every `:PLAN-REF:`/`:CLOSES:` link
   whose *target* just moved files in steps 4–5 (i.e. both the issue and
   the epic it references were archived in this same pass), rewrite the
   link's `file:` component to point at the new file (`ISSUES.org` →
   `RESOLVED.org`, `PLAN.org` → `COMPLETED.org`) so the link still resolves.
   A link whose target did *not* move in this pass needs no change — its
   `CUSTOM_ID` is unaffected regardless of which file currently holds it.
   (This includes the case where a fix is `DONE` and archived but its issue
   is not: the archived node's `:CLOSES:` still names `ISSUES.org`, which is
   correct — leave it.)

   Rewrite the `:BLOCKED-BY:` links in a different way. For every
   `:BLOCKED-BY:` link in `PLAN.org` or `COMPLETED.org` whose blocker
   moved to `COMPLETED.org` in step 5, change `file:PLAN.org` to
   `file:COMPLETED.org`. Do this also when the item stays in `PLAN.org`.
   An item that stays can still name the archived blocker.

7. **Report** exactly what moved (issue → `RESOLVED.org`, epic →
   `COMPLETED.org`), what links were rewritten, what was skipped and why,
   and the sync anomalies from step 1.

## What this skill does not do

It never invents a state transition beyond what `org-plan-sync` already
performs — an issue must already be `RESOLVED` and an epic already fully
`DONE` before this skill will move them. It does not delete anything; a
move is always a cut-and-append, preserving the full subtree.
