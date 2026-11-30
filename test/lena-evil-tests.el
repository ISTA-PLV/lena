;;; lena-evil-tests.el --- Tests for lena-evil  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Klaus Kraßnitzer

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see lena/LICENSE.GPL3.

;;; Commentary:

;; Tests for the Evil bindings of the infoview.  They are skipped unless
;; Evil is in `load-path'.

;;; Code:

(require 'ert)
(require 'lena-evil)
(require 'lena-test-helpers)

(ert-deftest lena-evil-test-keys ()
  "In Evil's normal state, the infoview and its help buffer have their keys."
  (unless (require 'evil nil t)
    (ert-skip "Evil is not installed"))
  (lena-evil-setup)
  (evil-set-leader 'normal (kbd ",") 'localleader)
  (lena-test-with-goals
    (evil-local-mode)
    (evil-normal-state)
    (pcase-dolist (`(,key . ,command)
                   '(("]g" . lena-infoview-next-goal)
                     ("[g" . lena-infoview-previous-goal)
                     ("]h" . outline-next-visible-heading)
                     ("gr" . lena-infoview-refresh)
                     ("K" . lena-infoview-describe)
                     ("q" . quit-window)
                     (", v" . lena-infoview-view-options)
                     (", y" . lena-infoview-copy-goal)))
      (should (eq (key-binding (kbd key)) command)))
    ;; Subterms keep their own keys.
    (lena-test-goto "IProp GF")
    (should (eq (key-binding (kbd "RET")) #'lena-infoview-describe)))
  (with-current-buffer (lena-infoview--help-buffer)
    (unwind-protect
        (progn
          (evil-local-mode)
          (evil-normal-state)
          (should (eq (key-binding (kbd "K")) #'lena-infoview-describe))
          (should (eq (key-binding (kbd "q")) #'quit-window)))
      (kill-buffer)))
  ;; In Lena buffers, K describes what is at point, and J goes into a
  ;; popup peeked at; otherwise it joins lines, and inserts J.
  (with-temp-buffer
    (lena-mode)
    (evil-local-mode)
    (evil-normal-state)
    (should (eq (key-binding (kbd "K")) #'lena-describe-at-point))
    (should (eq (key-binding (kbd "J")) #'evil-join))
    (cl-letf (((symbol-function 'lena-infoview--peek-window)
               #'selected-window))
      (let ((overriding-terminal-local-map lena-infoview-peek-map))
        (should (eq (key-binding (kbd "J")) #'lena-infoview-enter-peek))
        (should (eq (key-binding (kbd "q")) #'lena-infoview-close-peek))
        (evil-insert-state)
        (should (eq (key-binding (kbd "J")) #'self-insert-command))
        (should (eq (key-binding (kbd "q")) #'self-insert-command))))))

(ert-deftest lena-evil-test-shift-width ()
  "`<' and `>' shift by `lena-indent-offset', even from directory variables."
  (unless (require 'evil nil t)
    (ert-skip "Evil is not installed"))
  (lena-evil-setup)
  (with-temp-buffer
    (lena-mode)
    (should (= evil-shift-width 2))
    ;; As `hack-local-variables' does for a directory variable.
    (setq-local lena-indent-offset 4)
    (run-hooks 'hack-local-variables-hook)
    (should (= evil-shift-width 4))))

(provide 'lena-evil-tests)

;;; lena-evil-tests.el ends here
