#!/usr/bin/env bash
# Tests for the help, plugin-install*, and plugin-update* targets of the
# Makefile, for the skill frontmatter conventions, and for the Emacs command
# that the test targets use.
# The tests do not change the user's Claude Code, Antigravity, or Codex config.
set -u

failures=0
ran=0

check() {
  local name=$1 expected=$2 actual=$3
  ran=$((ran + 1))
  if [[ "$actual" == "$expected" ]]; then
    echo "PASS $name"
  else
    echo "FAIL $name"
    diff <(echo "$expected") <(echo "$actual")
    failures=$((failures + 1))
  fi
}

test_claude_dry_run_prints_the_cli_commands() {
  local expected
  expected="claude plugin marketplace add $PWD
claude plugin install --scope user emacs-interaction@my-emacs
claude plugin marketplace update my-emacs
claude plugin update --scope user emacs-interaction@my-emacs"
  check "claude dry run prints the CLI commands" "$expected" \
        "$(make -s -n plugin-install-claude plugin-update-claude 2>&1)"
}

test_antigravity_dry_run_prints_the_cli_commands() {
  local expected
  expected="agy plugin validate $PWD --strict
agy plugin install $PWD
agy plugin validate $PWD --strict
agy plugin uninstall emacs-interaction
agy plugin install $PWD"
  check "antigravity dry run prints the CLI commands" "$expected" \
        "$(make -s -n plugin-install-antigravity plugin-update-antigravity 2>&1)"
}

test_umbrella_targets_cover_all_three_tools() {
  local install_out update_out missing=""
  install_out=$(make -s -n plugin-install CODEX_SKILLS_DIR=/tmp/codex-test-skills 2>&1)
  update_out=$(make -s -n plugin-update CODEX_SKILLS_DIR=/tmp/codex-test-skills 2>&1)

  grep -qF "claude plugin install --scope user emacs-interaction@my-emacs" <<<"$install_out" || missing+="install-claude "
  grep -qF "agy plugin install $PWD" <<<"$install_out" || missing+="install-antigravity "
  grep -qF "/tmp/codex-test-skills" <<<"$install_out" || missing+="install-codex "

  grep -qF "claude plugin update --scope user emacs-interaction@my-emacs" <<<"$update_out" || missing+="update-claude "
  grep -qF "agy plugin uninstall emacs-interaction" <<<"$update_out" || missing+="update-antigravity "
  grep -qF "/tmp/codex-test-skills" <<<"$update_out" || missing+="update-codex "

  check "umbrella targets cover all three tools" "" "$missing"
}

test_codex_install_and_update_sync_and_prune_skills() {
  local dir expected_skills actual_skills stale_state unrelated_state
  dir=$(mktemp -d)
  mkdir -p "$dir/.system" "$dir/other-skill"
  printf "keep\n" >"$dir/other-skill/SKILL.md"

  if ! make -s plugin-install-codex CODEX_SKILLS_DIR="$dir" >/dev/null 2>&1; then
    rm -rf "$dir"
    check "codex install and update sync and prune skills" "ok" "install failed"
    return
  fi

  # Simulate a previously installed skill that was removed from this repo,
  # and verify an edited file is overwritten on update.
  mkdir -p "$dir/removed-skill"
  printf "stale\n" >"$dir/removed-skill/SKILL.md"
  printf "removed-skill\n" >>"$dir/.emacs-interaction.manifest"
  printf "outdated\n" >"$dir/run-ert/SKILL.md"

  if ! make -s plugin-update-codex CODEX_SKILLS_DIR="$dir" >/dev/null 2>&1; then
    rm -rf "$dir"
    check "codex install and update sync and prune skills" "ok" "update failed"
    return
  fi

  expected_skills=$(for d in skills/*/; do basename "$d"; done | sort)
  actual_skills=$(for d in "$dir"/*/; do
    b=$(basename "$d")
    [[ "$b" == "other-skill" ]] && continue
    [[ -f "$d/SKILL.md" ]] && echo "$b"
  done | sort)

  stale_state="removed"
  [[ -e "$dir/removed-skill" ]] && stale_state="still-present"

  unrelated_state="kept"
  [[ -d "$dir/.system" && -f "$dir/other-skill/SKILL.md" ]] || unrelated_state="clobbered"

  local refreshed="yes"
  cmp -s skills/run-ert/SKILL.md "$dir/run-ert/SKILL.md" || refreshed="no"

  rm -rf "$dir"
  check "codex install and update sync all skills" "$expected_skills" "$actual_skills"
  check "codex update prunes removed skill, preserves others, and refreshes files" \
        "removed kept yes" "$stale_state $unrelated_state $refreshed"
}

test_missing_manifest_stops_make() {
  local status=""
  if make -s -n plugin-install-claude MARKETPLACE_JSON=/dev/null >/dev/null 2>&1; then
    status+="claude-succeeded "
  fi
  if make -s -n plugin-update-antigravity AGY_PLUGIN_JSON=/dev/null >/dev/null 2>&1; then
    status+="agy-succeeded "
  fi
  if make -s -n plugin-install-codex AGY_PLUGIN_JSON=/dev/null >/dev/null 2>&1; then
    status+="codex-succeeded "
  fi
  check "missing manifest name stops make" "" "$status"
}

test_skills_have_valid_frontmatter() {
  local problems="" d dir_name fm_name fm_desc
  for d in skills/*/; do
    dir_name=$(basename "$d")
    if [[ ! -f "${d}SKILL.md" ]]; then
      problems+="$dir_name:missing-SKILL.md "
      continue
    fi
    fm_name=$(awk 'NR==1 && $0=="---" {in_fm=1; next} in_fm && $0=="---" {exit} in_fm && /^name:/ {sub(/^name:[[:space:]]*/, ""); print; exit}' "${d}SKILL.md")
    fm_desc=$(awk 'NR==1 && $0=="---" {in_fm=1; next} in_fm && $0=="---" {exit} in_fm && /^description:/ {sub(/^description:[[:space:]]*/, ""); print; exit}' "${d}SKILL.md")
    if [[ "$fm_name" != "$dir_name" ]]; then
      problems+="$dir_name:name-mismatch($fm_name) "
    fi
    if [[ -z "$fm_desc" ]]; then
      problems+="$dir_name:missing-description "
    fi
  done
  check "all skills have matching name and non-empty description" "" "$problems"
}

# The phony targets that make reads from the Makefile, one on each line.
phony_targets() {
  make -pRrq -f Makefile : 2>/dev/null \
    | sed -n 's/^\.PHONY: //p' | tr ' ' '\n' | grep -v '^$' | sort -u
}

test_help_lists_each_other_target_with_a_description() {
  local help missing="" target targets
  help=$(make -s help 2>&1)
  targets=$(phony_targets | grep -vx help)
  [[ -n "$targets" ]] || missing="no phony targets found "
  for target in $targets; do
    grep -Eq "^  $target +[^ ]" <<<"$help" || missing+="$target "
  done
  check "help lists each other target with a description" "" "$missing"
}

test_help_does_not_list_itself() {
  if grep -Eq '^  help ' <<<"$(make -s help 2>&1)"; then
    check "help does not list itself" "absent" "present"
  else
    check "help does not list itself" "absent" "absent"
  fi
}

test_help_does_not_read_the_manifest() {
  if make -s help MARKETPLACE_JSON=/dev/null AGY_PLUGIN_JSON=/dev/null >/dev/null 2>&1; then
    check "help does not read the manifests" "make succeeds" "make succeeds"
  else
    check "help does not read the manifests" "make succeeds" "make fails"
  fi
}

# The Emacs batch command that the test targets use.
batch_command() {
  make -s --eval 'print-batch: ; $(info $(BATCH))' print-batch
}

test_batch_loads_source_newer_than_its_elc() {
  local dir actual
  dir=$(mktemp -d)
  printf "(defconst probe-value 'old)\n(provide 'probe)\n" >"$dir/probe.el"
  "${EMACS:-emacs}" --batch -f batch-byte-compile "$dir/probe.el" >/dev/null 2>&1
  if [[ ! -f "$dir/probe.elc" ]]; then
    rm -rf "$dir"
    check "batch loads a source newer than its .elc" "probe.elc" "no probe.elc"
    return
  fi
  printf "(defconst probe-value 'new)\n(provide 'probe)\n" >"$dir/probe.el"
  touch -d "@$(( $(date +%s) + 60 ))" "$dir/probe.el"
  # bash -c parses the quotes in the command, as make does.
  actual=$(bash -c "$(batch_command)"' -L "$1" --eval "$2"' _ "$dir" \
             "(progn (require 'probe) (princ probe-value))" 2>/dev/null)
  rm -rf "$dir"
  check "batch loads a source newer than its .elc" "new" "$actual"
}

test_claude_dry_run_prints_the_cli_commands
test_antigravity_dry_run_prints_the_cli_commands
test_umbrella_targets_cover_all_three_tools
test_codex_install_and_update_sync_and_prune_skills
test_missing_manifest_stops_make
test_skills_have_valid_frontmatter
test_help_lists_each_other_target_with_a_description
test_help_does_not_list_itself
test_help_does_not_read_the_manifest
test_batch_loads_source_newer_than_its_elc

echo "Ran $ran tests, $failures unexpected"
exit $((failures > 0))
