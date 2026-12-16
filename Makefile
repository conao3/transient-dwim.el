## Makefile

# Copyright (C) 2019  Naoya Yamashita

# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as
# published by the Free Software Foundation, either version 3 of the
# License, or (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU Affero General Public License for more details.

# You should have received a copy of the GNU Affero General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := transient-dwim
REPO_NAME    := transient-dwim.el

EMACS        ?= emacs
CASK         ?= cask
EMACS_BATCH   = $(if $(strip $(CASK)),$(CASK) exec )$(EMACS) -Q --batch
LINT_EMACS    = $(if $(strip $(CASK)),$(CASK) emacs --batch,$(EMACS_BATCH))
ELS          := $(PACKAGE_NAME).el
export EMACS

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help deps build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Check package metadata and documentation)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info Set CASK= for an offline run with dependencies already on the load path.)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

deps:
ifneq ($(strip $(CASK)),)
	$(CASK) install
endif

##############################

build: deps
	$(EMACS_BATCH) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(ELS)

lint: deps
	$(LINT_EMACS) -l package-lint -f package-lint-batch-and-exit $(ELS)
	$(EMACS_BATCH) -l cl-lib -l checkdoc --eval \
		"(cl-letf (((symbol-function 'warn) #'error)) (checkdoc-file \"$(ELS)\"))"

test: build
	$(EMACS_BATCH) -L . -l tests/$(PACKAGE_NAME)-tests.el -f ert-run-tests-batch-and-exit

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
