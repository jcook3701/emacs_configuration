;;; load-shim.el --- Test only: load the configuration without installing packages  -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: Copyright (c) 2026, Jared W. Cook
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by `make test' before early-init.el and init.el, never by the real configuration.
;; elpaca would clone itself and every package by git (mostly from GitHub), which native CI cannot reach, so its
;; entry points become no-ops and use-package never installs anything.  The load then checks that every
;; configuration file loads without errors; packages that are not installed are skipped by use-package.

;;; Code:

(provide 'elpaca)
(provide 'elpaca-autoloads)

(defmacro elpaca (&rest _)
  "Test stub: install nothing."
  nil)

(defun elpaca-wait (&rest _)
  "Test stub: nothing to wait for."
  nil)

(defun elpaca-process-queues (&rest _)
  "Test stub: no queues."
  nil)

(defun elpaca-generate-autoloads (&rest _)
  "Test stub: no autoloads to generate."
  nil)

(defun elpaca-use-package-mode (&rest _)
  "Test stub: use-package keeps its own behaviour."
  nil)

;; The configuration writes elpaca recipes in :ensure (for example (:host github :repo ...)), which only
;; elpaca-use-package understands.  Make :ensure accept anything and install nothing; init.el sets
;; `use-package-always-ensure' to t later, which then has no effect either.
(require 'use-package)
(require 'use-package-ensure)
(setq use-package-always-ensure nil
      use-package-ensure-function #'ignore)

(defun use-package-normalize/:ensure (_name _keyword _args)
  "Test stub: accept any :ensure value."
  nil)

(defun use-package-handler/:ensure (name _keyword _ensure rest state)
  "Test stub: install nothing for NAME, process REST with STATE."
  (use-package-process-keywords name rest state))

;;; load-shim.el ends here
