# SPDX-FileCopyrightText: Copyright (c) 2026, Jared W. Cook
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Standard CI interface (every repository): `make CI=1 install`, then `make CI=1 test`.
# test mirrors the GitHub "Emacs Lint" workflow: byte-compile init.el and early-init.el, package-lint every .el file,
# and checkdoc every .el file. Native CI uses Emacs 30.1 from Debian bookworm-backports (GitHub: 29.4; use-package
# is built in since 29) and package-lint from Debian (elpa-package-lint), so no package archive is needed.

EMACS ?= emacs
# Emacs comes from the signed Debian archive over https (the CI package proxy only tunnels https). In CI the
# standard workflow runs `install` as root in the shared Debian image; elsewhere it only checks Emacs is there.
APT_SOURCES := /etc/apt/sources.list.d/debian.sources
APT := apt-get -o Acquire::https::Proxy=$(or $(https_proxy),DIRECT) -o Acquire::http::Proxy=DIRECT

LISP := $(sort $(shell find . -name '*.el' -not -path './.git/*' -not -path './.cask/*' -not -path './elpa/*'))

.PHONY: help install test

help: ## Show available targets.
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  %-10s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

install: ## CI: install Emacs 30 (bookworm-backports) and package-lint from Debian; elsewhere: check Emacs.
ifeq ($(CI),1)
	sed -i 's#http://deb.debian.org/#https://deb.debian.org/#g' $(APT_SOURCES)
	printf 'Types: deb\nURIs: https://deb.debian.org/debian\nSuites: bookworm-backports\nComponents: main\nSigned-By: /usr/share/keyrings/debian-archive-keyring.gpg\n' > /etc/apt/sources.list.d/backports.sources
	$(APT) update -qq
	# One transaction from backports: Emacs 30 breaks bookworm's dh-elpa-helper (<< 2.1.7), so elpa-package-lint
	# must get dh-elpa-helper from backports too.
	$(APT) install --yes --quiet --no-install-recommends --target-release bookworm-backports emacs-nox elpa-package-lint
endif
	$(EMACS) --version

test: ## Byte-compile the init files, then package-lint and checkdoc every Emacs Lisp file.
	$(EMACS) --batch -Q -f batch-byte-compile init.el early-init.el
	rm -f init.elc early-init.elc
	$(EMACS) --batch -Q --eval "(progn (package-initialize) (require 'seq) (require 'package-lint) (dolist (file (list $(foreach f,$(LISP),\"$(f)\"))) (with-temp-buffer (insert-file-contents file) (emacs-lisp-mode) (package-lint-buffer file))))"
	$(EMACS) --batch -Q --eval "(progn (require 'checkdoc) (dolist (file (list $(foreach f,$(LISP),\"$(f)\"))) (find-file file) (unless (checkdoc nil t) (kill-emacs 1))))"
