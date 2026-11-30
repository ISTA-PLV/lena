;;; lena-evil.el --- Evil bindings for Lena's infoview  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Klaus Kraßnitzer

;; Author: Klaus Kraßnitzer <klaus.krassnitzer@ista.ac.at>
;; Keywords: languages
;; Maintainer: Klaus Kraßnitzer <klaus.krassnitzer@ista.ac.at>
;;             Alex Loitzl <alexander.loitzl@ista.ac.at>
;; Package-Requires: ((emacs "31.1") (evil "1.15.0") (lena "0.8.3"))
;; SPDX-License-Identifier: GPL-3.0-only
;; URL: https://github.com/ISTA-PLV/lena
;; Version: 0.8.3

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.

;;; Commentary:

;; Bindings for users of Evil in the infoview and in its help buffer.
;; In Evil's normal state, most of the infoview's own keys are motions;
;; these bindings follow the conventions of evil-collection, like `gr'
;; to refresh, and the infoview of lean.nvim, like `]g' for the next
;; goal:
;;
;;   ]g [g   next and previous goal
;;   ]h [h   next and previous heading
;;   gr      refresh
;;   K       describe the subterm at point
;;   q       quit
;;   <localleader> v   view options
;;   <localleader> y   copy the goal at point
;;
;; RET and `gd' work without them, as do Evil's folding commands, such as
;; `za'.  The local-leader keys need a local leader, see
;; `evil-set-leader'.
;;
;; Nothing is bound until `lena-evil-setup' is called, for instance:
;;
;;   (with-eval-after-load 'evil (lena-evil-setup))

;;; Code:

(require 'lena)
(require 'lena-infoview)

(declare-function evil-define-key* "evil-core")
(declare-function evil-normalize-keymaps "evil-core")
(defvar evil-shift-width)

(defun lena-evil-shift-width ()
  "Make Evil's `<' and `>' shift by `lena-indent-offset'.
Set it again once directory and file variables are applied, since
they may change `lena-indent-offset' after `lena-mode-hook' has run."
  (setq-local evil-shift-width lena-indent-offset)
  (add-hook 'hack-local-variables-hook #'lena-evil-shift-width nil t))

;;;###autoload
(defun lena-evil-setup ()
  "Bind keys for Evil in Lena's infoview and its help buffer."
  (require 'evil)
  (add-hook 'lena-mode-hook #'lena-evil-shift-width)
  (evil-define-key* '(normal motion) lena-infoview-mode-map
    "]g" #'lena-infoview-next-goal
    "[g" #'lena-infoview-previous-goal
    "]h" #'outline-next-visible-heading
    "[h" #'outline-previous-visible-heading
    "gr" #'lena-infoview-refresh
    "K" #'lena-infoview-describe
    "q" #'quit-window
    (kbd "<localleader>v") #'lena-infoview-view-options
    (kbd "<localleader>y") #'lena-infoview-copy-goal)
  ;; In a popup, q closes it and goes back to where it was asked from.
  (evil-define-key* '(normal motion) lena-infoview-help-mode-map
    "K" #'lena-infoview-describe
    "q" #'quit-window)
  ;; Popups open below the subterm, so J goes down into the one peeked
  ;; at; elsewhere, J joins lines as usual.
  (keymap-set lena-infoview-peek-map "J"
              '(menu-item "" lena-infoview-enter-peek
                          :filter lena-infoview--peek-key))
  (with-eval-after-load 'lena
    (evil-define-key* '(normal motion) lena-mode-map
      "K" #'lena-describe-at-point))
  ;; Evil takes the keys of a buffer's modes when it enters a state, so
  ;; buffers in a state already, as the first Lean buffer in Doom
  ;; Emacs, would only see these keys once they change state.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (bound-and-true-p evil-local-mode)
                 (derived-mode-p 'lena-mode 'lena-infoview-mode
                                 'lena-infoview-help-mode))
        (evil-normalize-keymaps)))))

(provide 'lena-evil)

;;; lena-evil.el ends here
