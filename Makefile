EMACS ?= emacs
ELPA   = $(HOME)/.emacs.d/elpa

# The test targets share no artifacts, so run them concurrently; -Otarget
# keeps each target's output whole instead of interleaving three test logs.
MAKEFLAGS += -j -Otarget

# ELPA package directories needed for batch loading
GPTEL_DIR     = $(firstword $(wildcard $(ELPA)/gptel-[0-9]*))
TRANSIENT_DIR = $(firstword $(wildcard $(ELPA)/transient-[0-9]*))
COMPAT_DIR    = $(firstword $(wildcard $(ELPA)/compat-[0-9]*))
PCRE2EL_DIR   = $(firstword $(wildcard $(ELPA)/pcre2el-[0-9]*))

# use-package :pin melpa requires package-archives to include MELPA
PKG_INIT = --eval '(require (quote package))' \
  --eval '(add-to-list (quote package-archives) (cons "melpa" "https://melpa.org/packages/"))' \
  --eval '(package-initialize)'

# BATCH is the Emacs command of every test target.  test-plugin-make.sh
# reads this variable, so keep its name.
# load-prefer-newer: `make compile' leaves .elc files.  Without it, a test
# loads an old .elc file in place of a newer source file.
BATCH = $(EMACS) --batch -L . --eval '(setq load-prefer-newer t)'
BATCH_FULL = $(BATCH) \
  -L $(GPTEL_DIR) \
  -L $(TRANSIENT_DIR) \
  -L $(COMPAT_DIR) \
  -L $(PCRE2EL_DIR) \
  $(PKG_INIT)

COMPILE_FILES = my-racket-extras.el my-gptel.el my-closet.el my-granule-mode.el my-reading-mode.el my-fold-ellipsis.el my-claude-transcript.el

# Plugin and skill installation for Claude Code, Antigravity, and Codex.
# Each manifest owns its plugin/marketplace names; read them rather than repeating.
CLAUDE           ?= claude
AGY              ?= agy
CODEX_HOME       ?= $(HOME)/.codex
CODEX_SKILLS_DIR ?= $(CODEX_HOME)/skills

MARKETPLACE_JSON ?= .claude-plugin/marketplace.json
AGY_PLUGIN_JSON  ?= .antigravity-plugin/plugin.json

# Read one field of a JSON manifest. Stop make if the field is empty.
json-field = $(or $(shell jq -er '$(2)' $(1) 2>/dev/null),\
  $(error No $(2) in $(1)))

MARKETPLACE    = $(call json-field,$(MARKETPLACE_JSON),.name)
PLUGIN         = $(call json-field,$(MARKETPLACE_JSON),.plugins[0].name)
PLUGIN_ID      = $(PLUGIN)@$(MARKETPLACE)
AGY_PLUGIN     = $(call json-field,$(AGY_PLUGIN_JSON),.name)
CODEX_MANIFEST = $(CODEX_SKILLS_DIR)/.$(AGY_PLUGIN).manifest

define sync-codex-skills
	set -eu; \
	mkdir -p "$(CODEX_SKILLS_DIR)"; \
	if [ -f "$(CODEX_MANIFEST)" ]; then \
	  while IFS= read -r old; do \
	    case "$$old" in ""|*/*|.|..) continue ;; esac; \
	    if [ ! -d "$(CURDIR)/skills/$$old" ]; then rm -rf "$(CODEX_SKILLS_DIR)/$$old"; fi; \
	  done < "$(CODEX_MANIFEST)"; \
	fi; \
	: > "$(CODEX_MANIFEST)"; \
	for d in "$(CURDIR)"/skills/*/; do \
	  [ -f "$${d}SKILL.md" ] || continue; \
	  name=$$(basename "$$d"); \
	  rm -rf "$(CODEX_SKILLS_DIR)/$$name"; \
	  cp -R "$${d%/}" "$(CODEX_SKILLS_DIR)/$$name"; \
	  printf '%s\n' "$$name" >> "$(CODEX_MANIFEST)"; \
	done
endef

.PHONY: all compile test test-themes test-gptel test-claude-vterm test-agent-shell test-claude-transcript test-reading-mode test-fold-ellipsis
.PHONY: test-plugin-make help
.PHONY: plugin-install plugin-update
.PHONY: plugin-install-claude plugin-update-claude
.PHONY: plugin-install-antigravity plugin-update-antigravity
.PHONY: plugin-install-codex plugin-update-codex

all: compile ## Byte-compile the Emacs Lisp files (default)

compile: ## Byte-compile the Emacs Lisp files
	$(BATCH_FULL) $(patsubst %,-l %,$(COMPILE_FILES)) \
	  --eval '(batch-byte-compile)' $(COMPILE_FILES)

test: test-themes test-gptel test-claude-vterm test-agent-shell test-claude-transcript test-reading-mode test-fold-ellipsis test-plugin-make ## Run all tests

test-themes: ## Run the theme tests
	$(BATCH) -l test-my-themes.el -f ert-run-tests-batch-and-exit

test-gptel: ## Run the GPTel tests
	$(BATCH_FULL) -l test-my-gptel.el -f ert-run-tests-batch-and-exit

test-claude-vterm: ## Run the Claude vterm tests
	$(BATCH) -l test-my-claude-vterm.el -f ert-run-tests-batch-and-exit

test-agent-shell: ## Run the agent-shell session tests
	$(BATCH) -l test-my-agent-shell.el -f ert-run-tests-batch-and-exit

test-claude-transcript: ## Run the Claude transcript viewer tests
	$(BATCH) -l test-my-claude-transcript.el -f ert-run-tests-batch-and-exit

test-reading-mode: ## Run the reading mode tests
	$(BATCH) -l test-my-reading-mode.el -f ert-run-tests-batch-and-exit

test-fold-ellipsis: ## Run the fold ellipsis tests
	$(BATCH) -l test-my-fold-ellipsis.el -f ert-run-tests-batch-and-exit

test-plugin-make: ## Run the Makefile tests
	./test-plugin-make.sh

# Umbrella targets: install or update for Claude Code, Antigravity, and Codex.
plugin-install: plugin-install-claude plugin-install-antigravity plugin-install-codex ## Install skills/plugins for Claude Code, Antigravity, and Codex

plugin-update: plugin-update-claude plugin-update-antigravity plugin-update-codex ## Update skills/plugins for Claude Code, Antigravity, and Codex

# Register this repository as a marketplace, then install its plugin.
plugin-install-claude: ## Install the Claude Code plugin
	$(CLAUDE) plugin marketplace add $(CURDIR)
	$(CLAUDE) plugin install --scope user $(PLUGIN_ID)

# Read the marketplace again from this repository, then update the plugin.
# Claude Code applies the update after a restart.
plugin-update-claude: ## Update the Claude Code plugin
	$(CLAUDE) plugin marketplace update $(MARKETPLACE)
	$(CLAUDE) plugin update --scope user $(PLUGIN_ID)

# Validate and install this repository as an Antigravity plugin.
plugin-install-antigravity: ## Install the Antigravity plugin
	$(AGY) plugin validate $(CURDIR) --strict
	$(AGY) plugin install $(CURDIR)

# Reinstall the Antigravity plugin from this repository to pick up changes.
plugin-update-antigravity: ## Update the Antigravity plugin
	$(AGY) plugin validate $(CURDIR) --strict
	$(AGY) plugin uninstall $(AGY_PLUGIN)
	$(AGY) plugin install $(CURDIR)

# Sync skills into Codex's user skills directory ($CODEX_HOME/skills).
plugin-install-codex: ## Install the Codex skills
	$(sync-codex-skills)

# Re-sync skills into Codex's user skills directory and prune removed skills.
plugin-update-codex: ## Update the Codex skills
	$(sync-codex-skills)

# List each target that has a "## description" comment on its rule line.
# To add a target to this list, put such a comment on its rule line.
help:
	@awk -F ':.*## ' '/^[A-Za-z0-9_-]+:.*## / { printf "  %-28s %s\n", $$1, $$2 }' \
	  $(MAKEFILE_LIST)
