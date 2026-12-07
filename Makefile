# SPDX-FileCopyrightText: Copyright (c) 2026, Jared W. Cook
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Standard CI interface (every repository): `make CI=1 install`, then `make CI=1 test`.
# test byte-compiles init.el and early-init.el (PM decision, option 2). A batch load of the whole configuration
# was tried first and fails only because config/ide/flycheck.el is not in the repository: .gitignore's
# "flycheck*" pattern excludes it, so ide.el's (load ".../ide/flycheck.el") errors in a fresh clone.
# Native CI uses Emacs 30.1 from Debian bookworm-backports (GitHub: 29.4; use-package is built in since 29).

EMACS ?= emacs
# Emacs comes from the signed Debian archive over https (the CI package proxy only tunnels https). In CI the
# standard workflow runs `install` as root in the shared Debian image; elsewhere it only checks Emacs is there.
APT_SOURCES := /etc/apt/sources.list.d/debian.sources
APT := apt-get -o Acquire::https::Proxy=$(or $(https_proxy),DIRECT) -o Acquire::http::Proxy=DIRECT

.PHONY: help install test

help: ## Show available targets.
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  %-10s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

install: ## CI: install Emacs 30 from bookworm-backports; elsewhere: check Emacs.
ifeq ($(CI),1)
	sed -i 's#http://deb.debian.org/#https://deb.debian.org/#g' $(APT_SOURCES)
	printf 'Types: deb\nURIs: https://deb.debian.org/debian\nSuites: bookworm-backports\nComponents: main\nSigned-By: /usr/share/keyrings/debian-archive-keyring.gpg\n' > /etc/apt/sources.list.d/backports.sources
	$(APT) update -qq
	$(APT) install --yes --quiet --no-install-recommends --target-release bookworm-backports emacs-nox
endif
	$(EMACS) --version

test: ## Byte-compile the init files.
	$(EMACS) --batch -Q -f batch-byte-compile init.el early-init.el
	rm -f init.elc early-init.elc
