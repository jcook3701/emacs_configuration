# SPDX-FileCopyrightText: Copyright (c) 2026, Jared W. Cook
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Standard CI interface (every repository): `make CI=1 install`, then `make CI=1 test`.
# test byte-compiles init.el and early-init.el, then loads the whole configuration in batch mode and fails on any
# load error. Packages are not installed for that load: test/load-shim.el turns elpaca into no-ops and stops
# use-package from installing (elpaca would clone every package from GitHub, which native CI cannot reach).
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

test: ## Byte-compile the init files, then load the whole configuration in batch mode (packages stubbed).
	$(EMACS) --batch -Q -f batch-byte-compile init.el early-init.el
	rm -f init.elc early-init.elc
	# init.el loads ~/.emacs.d/...: a throwaway HOME whose .emacs.d holds this checkout's files.
	home=$$(mktemp -d) && trap 'rm -rf "$$home"' EXIT && \
	mkdir -p "$$home/.emacs.d/elpaca/repos/elpaca" && \
	for f in init.el early-init.el config; do ln -s "$(CURDIR)/$$f" "$$home/.emacs.d/$$f"; done && \
	HOME="$$home" $(EMACS) --batch -Q -l "$(CURDIR)/test/load-shim.el" -l "$$home/.emacs.d/early-init.el" \
	  -l "$$home/.emacs.d/init.el" --eval '(message "configuration loaded without errors")'
