;;; lena-infoview-hover.el --- Information on subterms in Lena's infoview  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Klaus Kraßnitzer

;; SPDX-License-Identifier: GPL-3.0-only

;; This is licensed under GNU General Public License (version 3 only),
;; see LICENSE.GPL3.

;;; Commentary:

;; Every subterm that the infoview shows carries a reference to what the
;; server knows about it (see `lena-render').  This file asks the server
;; about the subterm at point, as an editor asks about the symbol at
;; point in source code:
;;
;; - ElDoc shows the subterm with all its arguments made explicit and its
;;   type in the echo area, and its documentation in `eldoc-doc-buffer'.
;;   Packages that show ElDoc elsewhere, such as in a child frame, show
;;   it there.
;;
;; - With `tooltip-mode', the tooltip of a subterm under the mouse shows
;;   the same documentation, as Flymake's tooltips show diagnostics.
;;
;; - `lena-infoview-describe', on RET, a click, or `C-h .', shows the
;;   same and more in a help buffer of its own, in a popup below the
;;   subterm: a child frame that opens without moving point.  The
;;   subterms shown there can be described in turn, in a further popup
;;   on top.  In Doom Emacs, `K' does the same.
;;
;; - With `lena-infoview-help-display-action' nil, the help buffer opens
;;   in a window instead, like `describe-function' does in *Help*, and
;;   Help's history commands lead back.  Closing the help window returns
;;   to the infoview.
;;
;; - `lena-describe-at-point', on `C-h .' in Lena buffers, describes the
;;   name or tactic at point: Lean's hover and the expected type there.
;;
;; - `xref-find-definitions', on `M-.' or Doom's `gd', goes to where the
;;   subterm's head is defined; `M-,' or Doom's `C-o' come back.
;;
;; The functions here work in any buffer that shows rendered nodes and
;; whose `lena-infoview--handle' is the RPC handle through which their
;; references were obtained: the infoview and the help buffer.
;;
;; A description keeps the references of the subterms it shows for as
;; long as the help buffer's history can lead back to it, or its popup
;; is open.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eldoc)
(require 'help-mode)
(require 'visual-wrap)
(require 'xref)

(require 'lena-eglot)
(require 'lena-eglot-compat)
(require 'lena-render)
(require 'lena-rpc)

(defvar-local lena-infoview--handle nil
  "RPC handle through which the references shown in this buffer came.
References belong to an RPC session, so calls about them must use it.")

(defvar lena-infoview-node-map)

(defvar-local lena-infoview--info-cache nil
  "Documentation of the nodes shown, as far as asked for, or nil.
Maps nodes to (DOC . ECHO), see `lena-infoview--info-strings'.")

(defun lena-infoview--info-cache ()
  "Return the documentation of nodes of the current buffer, a table."
  (or lena-infoview--info-cache
      (setq lena-infoview--info-cache
            (make-hash-table :test #'eq :weakness 'key))))

(defvar-local lena-infoview--tooltip-node nil
  "The node whose documentation is being fetched for its tooltip.")

;;;; Content:

(defun lena-infoview--diff-note (status)
  "Return a sentence explaining STATUS, the diff status of a subterm."
  (pcase status
    ("wasChanged" "The tactic at point changed this subterm.")
    ("willChange" "The tactic at point will change this subterm.")
    ("wasInserted" "The tactic at point inserted this subterm.")
    ("willInsert" "The tactic at point will insert this subterm.")
    ("wasDeleted" "The tactic at point deleted this subterm.")
    ("willDelete" "The tactic at point will delete this subterm.")))

(defun lena-infoview--format-markup (markup)
  "Return MARKUP, Markdown, formatted as Eglot does, and trimmed.
Leave out the markup that Eglot hides, as the lines around code, since
point could not move up past them."
  (with-temp-buffer
    (insert (lena-eglot-compat-format-markup markup))
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'invisible nil
                                                 (point-max))))
          (if (get-text-property pos 'invisible)
              (delete-region pos next)
            (setq pos next)))))
    (string-trim (buffer-string))))

(defun lena-infoview--docstring (info)
  "Return the documentation in INFO, formatted, or nil.
Markdown is shown as Eglot shows it, with `markdown-mode' if installed."
  (let ((doc (plist-get info :doc)))
    (when (and (stringp doc) (not (string-blank-p doc)))
      (lena-infoview--format-markup doc))))

(defun lena-infoview--without-nodes (string)
  "Return a copy of STRING without the nodes in it."
  (let ((string (copy-sequence string)))
    (remove-list-of-text-properties 0 (length string) '(lena-node) string)
    string))

(defun lena-infoview--info-strings (info status)
  "Return the documentation of INFO, as (DOC . ECHO).
ECHO is the subterm and its type; DOC adds the documentation and an
explanation of STATUS, the diff status of the subterm."
  (let ((echo (lena-infoview--without-nodes
               (lena-render-result-text (lena-render-info info)))))
    (cons (string-join (delq nil (list echo
                                       (lena-infoview--docstring info)
                                       (lena-infoview--diff-note status)))
                       "\n\n")
          echo)))

;;;; Documentation of nodes:

(defun lena-infoview--fetch-info (node slot callback &optional failure)
  "Call CALLBACK with the documentation of NODE, as (DOC . ECHO).
Take it from the cache, at once, or ask Lean in the RPC slot SLOT and
cache the answer.  Call FAILURE, if non-nil, if Lean cannot answer."
  (if-let* ((strings (gethash node (lena-infoview--info-cache))))
      (funcall callback strings)
    (let ((cache (lena-infoview--info-cache))
          (owner (lena-rpc-make-owner)))
      (lena-rpc-info-to-interactive
       lena-infoview--handle (lena-render-node-info node)
       (lambda (info)
         (let ((strings (and info
                             (lena-infoview--info-strings
                              info (lena-render-node-diff-status node)))))
           ;; The strings refer to nothing on the server.
           (lena-rpc-owner-release owner)
           (if strings
               (progn (puthash node strings cache)
                      (funcall callback strings))
             (when failure (funcall failure nil)))))
       :owner owner :slot slot
       :failure (or failure #'ignore)))))

;;;; ElDoc:

(defun lena-infoview-eldoc-function (callback &rest _)
  "Report the subterm at point to ElDoc with CALLBACK.
The echo area shows the subterm with all its arguments made explicit,
and its type.  The documentation buffer of ElDoc also shows the
documentation of the subterm and how the tactic at point changes it."
  (when-let* ((node (lena-render-node-at (point)))
              ((lena-rpc-handle-live-p lena-infoview--handle)))
    (lena-infoview--fetch-info node 'infoview-eldoc
                               (pcase-lambda (`(,doc . ,echo))
                                 (funcall callback doc :echo echo)))
    t))

;;;; Tooltips:

(defun lena-infoview--node-under-mouse ()
  "Return the node under the mouse pointer, or nil."
  (pcase (mouse-pixel-position)
    (`(,frame ,(and x (pred numberp)) . ,y)
     (let* ((posn (posn-at-x-y x y frame))
            (window (posn-window posn))
            (pos (posn-point posn)))
       (when (and (windowp window) pos)
         (with-current-buffer (window-buffer window)
           (lena-render-node-at pos)))))))

(defun lena-infoview--tooltip-done (buffer node)
  "Note in BUFFER that the tooltip of NODE is no longer being fetched."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq lena-infoview--tooltip-node node)
        (setq lena-infoview--tooltip-node nil)))))

(defun lena-infoview--node-help-echo (window _object pos)
  "Return the tooltip for the subterm at POS in WINDOW, if there is one.
It is the documentation of the subterm, as in the documentation buffer
of ElDoc.  Without `tooltip-mode', Emacs would show it in the echo
area, where ElDoc shows the subterm at point; then there is none.
If the documentation is not known yet, ask Lean for it, return nil,
and show the tooltip once Lean answers, if the mouse is still there."
  (when (bound-and-true-p tooltip-mode)
    (with-current-buffer (if window (window-buffer window) (current-buffer))
      (when-let* ((node (lena-render-node-at pos))
                  ((lena-rpc-handle-live-p lena-infoview--handle)))
        (or (car (gethash node (lena-infoview--info-cache)))
            (let ((buffer (current-buffer)))
              (unless (eq node lena-infoview--tooltip-node)
                (setq lena-infoview--tooltip-node node)
                (lena-infoview--fetch-info
                 node 'infoview-tooltip
                 (lambda (strings)
                   (lena-infoview--tooltip-done buffer node)
                   (when (eq node (lena-infoview--node-under-mouse))
                     (funcall show-help-function (car strings))))
                 (lambda (_) (lena-infoview--tooltip-done buffer node))))
              nil))))))

;;;; Popup:

(defcustom lena-infoview-help-display-action
  '(lena-infoview-display-in-popup)
  "Action with which descriptions of subterms are shown, or nil.
The default, `(lena-infoview-display-in-popup)', shows descriptions in
popups below the subterm, without moving point.  Moving point, editing
or \\[keyboard-quit] closes the popup; describing the subterm again,
\\[lena-infoview-enter-peek], or a prefix argument enters it, and
\\[scroll-other-window] scrolls it.  In a popup, `q' closes it, and
\\[keyboard-quit] or selecting another window closes all, see
`lena-infoview-quit-popups'.  Where a frame cannot have child frames,
as in a daemon's initial frame, descriptions are shown by the next
action, or as with nil.
If nil, the help buffer is shown as other help buffers are, as
`display-buffer-alist' says.  Other values are actions as for
`display-buffer'; they take precedence over `display-buffer-alist', and
so over Doom Emacs' popup rules."
  :type '(choice (const :tag "Popup next to the subterm"
                        (lena-infoview-display-in-popup))
                 (const :tag "Like other help buffers" nil)
                 (sexp :tag "Other action"))
  :group 'lena-infoview)

(defvar lena-infoview--peek nil
  "Where a popup about to open belongs if it is not selected, or nil.
A list (WINDOW BUFFER POINT TICK) of the window that asked for it, its
buffer, and point and `buffer-chars-modified-tick' there at the time.
Bound while the popup opens.")

(defvar-local lena-infoview--help-level 1
  "Level of the current help buffer: 1, or more in stacked popups.")
;; Showing a description resets the local variables of its buffer.
(put 'lena-infoview--help-level 'permanent-local t)

(defconst lena-infoview--quit-commands
  '(keyboard-quit keyboard-escape-quit evil-force-normal-state doom/escape)
  "Commands that dismiss popups peeked at, and descriptions asked for.")

(defvar lena-infoview--dismissals 0
  "How often popups or descriptions asked for were dismissed.
A description whose answer comes after a dismissal is not shown.")

(defun lena-infoview--note-dismissal ()
  "Count the command just run if it dismisses, see `lena-infoview--dismissals'.
In `post-command-hook' once a description was asked for."
  (when (memq this-command lena-infoview--quit-commands)
    (cl-incf lena-infoview--dismissals)))

(defun lena-infoview--unpeek (frame)
  "Make FRAME, a popup, no longer peeked at, as when it is selected."
  (set-frame-parameter frame 'lena-infoview-peek nil)
  (redirect-frame-focus frame nil))

(defun lena-infoview--child-frames-p (&optional frame)
  "Return non-nil if FRAME, or the selected frame, can have child frames.
Not so on the initial terminal, as in batch mode or a daemon."
  (and (not (frame-initial-p frame))
       (or (display-graphic-p frame) (featurep 'tty-child-frames))))

(defun lena-infoview--popups-p ()
  "Return non-nil if descriptions are shown in popups.
See `lena-infoview-help-display-action'."
  (and (memq #'lena-infoview-display-in-popup
             (ensure-list (car lena-infoview-help-display-action)))
       (lena-infoview--child-frames-p)))

(defun lena-infoview--popup-p (&optional frame)
  "Return non-nil if FRAME, or the selected frame, is a popup of Lena."
  (frame-parameter frame 'lena-infoview-popup))

(defun lena-infoview--delete-popup (frame)
  "Delete FRAME, a popup, and its help buffer if that is a stacked level."
  (let ((buffer (window-buffer (frame-root-window frame))))
    (delete-frame frame)
    (when (and (buffer-live-p buffer)
               (> (buffer-local-value 'lena-infoview--help-level buffer) 1))
      (kill-buffer buffer))))

(defun lena-infoview-close-popups ()
  "Close all popups of descriptions.
Return to the window that the first was asked from, if it was selected."
  (interactive)
  (cl-incf lena-infoview--dismissals)
  (let* ((popups (seq-filter #'lena-infoview--popup-p (frame-list)))
         (inside (memq (selected-frame) popups))
         (origin (seq-some (lambda (frame)
                             (frame-parameter frame 'lena-infoview-origin))
                           (seq-remove (lambda (frame)
                                         (frame-parameter
                                          frame 'lena-infoview-popup-parent))
                                       popups))))
    (mapc #'lena-infoview--delete-popup popups)
    (when inside
      (lena-infoview--select-origin origin))))

(defun lena-infoview-quit-popups ()
  "Close all popups of descriptions, or quit what else there is to quit.
In a popup, this is \\[keyboard-quit].  It quits as that key does
elsewhere instead where that has its own use: with a popup peeked at
from here, which that closes, with an active region, a prefix argument,
or a keyboard macro being defined, and outside a popup."
  (interactive)
  (if (and (lena-infoview--popup-p)
           (not (or (lena-infoview--peeked-popup)
                    (region-active-p)
                    current-prefix-arg
                    defining-kbd-macro)))
      (lena-infoview-close-popups)
    ;; What the key runs elsewhere, as Doom Emacs' `doom/escape', and as
    ;; if the key ran it, for `lena-infoview--quit-commands'.
    (let ((quit (or (command-remapping #'keyboard-quit nil
                                       (list (current-global-map)))
                    #'keyboard-quit)))
      (setq this-command quit)
      (call-interactively quit))))

(defun lena-infoview--popup-key (command)
  "Return COMMAND in a popup, or nil.  A filter of keys of popups."
  (and (lena-infoview--popup-p) command))

(defun lena-infoview--select-origin (origin)
  "Select ORIGIN, the window that a popup was asked from, if it is live."
  (when (window-live-p origin)
    (select-frame-set-input-focus (window-frame origin))
    (select-window origin)))

(defun lena-infoview--fit-popup (window)
  "Fit the popup of WINDOW to the text it shows."
  ;; As small as the text, below the minimum size of windows, at most as
  ;; wide as the lines of Lean's documentation, and within the room
  ;; below the subterm and the frame's width: Emacs moves a popup that
  ;; does not fit over everything, the subterm too.
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (room (- (nth 3 (window-pixel-edges (frame-root-window parent)))
                  (cdr (frame-position frame))))
         (window-min-height 1)
         (window-min-width 1))
    (fit-frame-to-buffer
     frame (max 3 (min 25 (1- (/ room (frame-char-height frame))))) 1
     (min 100 (- (/ (frame-inner-width parent) (frame-char-width frame)) 2))
     10)))

(defun lena-infoview--close-popup (frame)
  "Delete FRAME, a popup, and select where it was asked from if selected.
Emacs calls this when `quit-window' closes the popup, as the frame's
`auto-hide-function', which deletes the frame instead of iconifying it
as `frame-auto-hide-function' would."
  (let ((inside (eq (selected-frame) frame))
        (origin (frame-parameter frame 'lena-infoview-origin)))
    (lena-infoview--delete-popup frame)
    (when inside
      (lena-infoview--select-origin origin))))

(defvar lena-infoview--return)

(defun lena-infoview--forget-return ()
  "Stop returning to the window that asked for the description."
  (setq lena-infoview--return nil)
  (remove-hook 'window-selection-change-functions
               #'lena-infoview--return-from-help))

(defun lena-infoview--peek-here ()
  "Return a peek, as `lena-infoview--peek', from point in this window."
  (list (selected-window) (current-buffer) (point)
        (buffer-chars-modified-tick)))

(defun lena-infoview--peek-at-point-p (peek)
  "Return non-nil if PEEK, as `lena-infoview--peek', is still asked for.
That is while its window is selected and shows its buffer, with point
where it was and the text unchanged."
  (pcase peek
    (`(,window ,buffer ,pos ,tick)
     (and (eq window (selected-window))
          (eq buffer (window-buffer window))
          (= pos (window-point window))
          (= tick (buffer-chars-modified-tick buffer))))))

(defun lena-infoview--peeked-popup ()
  "Return the popup that the selected window peeks at from point, or nil."
  (seq-find (lambda (frame)
              (lena-infoview--peek-at-point-p
               (frame-parameter frame 'lena-infoview-peek)))
            (frame-list)))

(defun lena-infoview--peek-window ()
  "Return the window of the popup that the selected window peeks at, or nil."
  (when-let* ((frame (lena-infoview--peeked-popup)))
    (frame-root-window frame)))

(defun lena-infoview--scroll-window ()
  "Return the window for \\[scroll-other-window]: a popup peeked at, if any."
  (or (lena-infoview--peek-window) (next-window)))

(defvar evil-state)

(defun lena-infoview--evil-command-state-p ()
  "Return non-nil in Evil's normal and motion states."
  (and (bound-and-true-p evil-local-mode)
       (memq evil-state '(normal motion))))

(defun lena-infoview--peek-key (command)
  "Return COMMAND where keys run commands rather than insert text, or nil.
That is in read-only buffers, and in Evil's normal and motion states,
while the selected window peeks at a popup.  A filter of the keys in
`lena-infoview-peek-map'."
  (and (or buffer-read-only (lena-infoview--evil-command-state-p))
       ;; Not from the minibuffer, where popups are left alone.
       (lena-infoview--peek-window)
       command))

(defvar-keymap lena-infoview-peek-map
  :doc "Keys while the selected window peeks at a popup.
A transient keymap, so they take precedence over others, also Evil's.
They apply where keys run commands, see `lena-infoview--peek-key'."
  "q" '(menu-item "" lena-infoview-close-peek
                  :filter lena-infoview--peek-key))

(defun lena-infoview-close-peek ()
  "Close the popup that the selected window peeks at."
  (interactive)
  (cl-incf lena-infoview--dismissals)
  (when-let* ((frame (lena-infoview--peeked-popup)))
    (lena-infoview--delete-popup frame)))

(defun lena-infoview-enter-peek ()
  "Select the popup that the selected window peeks at."
  (interactive)
  (lena-infoview--enter-popup
   (or (lena-infoview--peeked-popup) (user-error "No popup to enter"))))

(defun lena-infoview--enter-popup (frame)
  "Select FRAME, a popup that was only peeked at."
  (lena-infoview--unpeek frame)
  (select-frame-set-input-focus frame)
  (select-window (frame-root-window frame)))

(defun lena-infoview--refuse-focus ()
  "Select the window again that the selected popup is peeked at from.
With the focus following the mouse pointer and no window manager on X,
a popup that opens under the pointer gets the focus, and would get the
keys meant for that window.  A click into it still enters it."
  (pcase (frame-parameter nil 'lena-infoview-peek)
    ((and `(,origin . ,_)
          (guard (eq (framep (selected-frame)) 'x))
          (guard (window-live-p origin))
          (guard (memq (car-safe last-input-event) '(switch-frame focus-in))))
     (redirect-frame-focus (selected-frame) (window-frame origin))
     (select-frame (window-frame origin) 'norecord)
     (select-window origin 'norecord))))

(defun lena-infoview--prune-popups (&rest _)
  "Close the popups that are no longer looked at.
Keep the selected popup and those it was asked from, and the popups
peeked at from the selected window while point stays and the text is
unchanged;
left for that window, a popup is peeked at again.  \\[keyboard-quit]
closes the latter too.  Leaving a popup for another
window, by a command, a click, or one that shows a definition or the
goals, closes it, not while the minibuffer is used from it.  Run from
`window-selection-change-functions' and `post-command-hook' while a
popup is open."
  (lena-infoview--refuse-focus)
  (unless (or (minibufferp (window-buffer (selected-window)))
              ;; Only commands close popups, not the window system
              ;; moving the focus, as macOS may right after one opens.
              (memq (car-safe last-input-event)
                    '(switch-frame focus-in focus-out)))
    (let ((open nil)
          (quit (memq this-command lena-infoview--quit-commands))
          (keep (let ((frame (selected-frame)) (keep nil))
                  ;; The selected popup and those it was asked from.
                  (while (and frame (lena-infoview--popup-p frame))
                    ;; A click into a popup peeked at enters it.
                    (lena-infoview--unpeek frame)
                    (push frame keep)
                    (setq frame (frame-parameter
                                 frame 'lena-infoview-popup-parent)))
                  keep)))
      (dolist (frame (frame-list))
        (when (lena-infoview--popup-p frame)
          (if (or (memq frame keep)
                  (and (not quit)
                       (lena-infoview--peek-at-point-p
                        (frame-parameter frame 'lena-infoview-peek))))
              (setq open t)
            ;; The selection went elsewhere on purpose: do not return
            ;; to where the description was asked from.
            (lena-infoview--forget-return)
            (lena-infoview--delete-popup frame))))
      (unless open
        (remove-hook 'window-selection-change-functions
                     #'lena-infoview--prune-popups)
        (remove-hook 'post-command-hook #'lena-infoview--prune-popups)))))

(defun lena-infoview-display-in-popup (buffer alist)
  "Display BUFFER in a popup next to point, a child frame.
If a popup shows BUFFER already, as when a description leads to another,
show it there.  This is an action function for `display-buffer', see
there for ALIST; `lena-infoview-help-display-action' makes descriptions
use it.  Where the selected frame cannot have child frames, return nil,
so that `display-buffer' goes on to its other actions."
  (when (lena-infoview--child-frames-p)
    (if-let* ((old (get-buffer-window buffer t))
              ((lena-infoview--popup-p (window-frame old))))
        (let ((frame (window-frame old)))
          ;; It now belongs to the subterm just described.
          (set-frame-parameter frame 'lena-infoview-origin (selected-window))
          (set-frame-parameter frame 'lena-infoview-peek lena-infoview--peek)
          (lena-infoview--fit-popup old)
          old)
      (let* ((origin (selected-window))
             (from (window-frame origin))
             (edges (window-inside-pixel-edges origin))
             (xy (posn-x-y (posn-at-point (window-point origin) origin)))
             ;; A popup asked for from another is a child of the same
             ;; frame, not of the popup, which would confine it.
             (offset (if (lena-infoview--popup-p from)
                         (frame-position from)
                       '(0 . 0)))
             ;; Not for this frame: hooks that set up frames for the
             ;; user, such as perspectives and workspaces.
             (after-make-frame-functions nil)
             (window
              (display-buffer-in-child-frame
               buffer
               `((child-frame-parameters
                  (parent-frame . ,(frame-root-frame from))
                  (left . ,(+ (car offset) (nth 0 edges) (car xy)))
                  (top . ,(+ (cdr offset) (nth 1 edges) (cdr xy)
                             (default-line-height)))
                  (lena-infoview-popup . t)
                  (lena-infoview-origin . ,origin)
                  (lena-infoview-popup-parent
                   . ,(and (lena-infoview--popup-p from) from))
                  (lena-infoview-peek . ,lena-infoview--peek)
                  ;; Peeking leaves the focus where it is, also on macOS.
                  (no-focus-on-map . ,(and lena-infoview--peek t))
                  ;; Prompts from the popup use the minibuffer of the
                  ;; frame it belongs to.
                  (minibuffer . ,(minibuffer-window))
                  ;; The font of that frame, which may differ from the
                  ;; default of new frames, as when it is set by monitor.
                  (font . ,(frame-parameter (frame-root-frame from) 'font))
                  ;; About as much space around the text as in tooltips.
                  (left-fringe . 4) (right-fringe . 4)
                  ;; A title bar in a GUI, but a border on a terminal.
                  (undecorated . ,(display-graphic-p))
                  (child-frame-border-width . 1)
                  (unsplittable . t) (no-other-frame . t)
                  (desktop-dont-save . t) (vertical-scroll-bars . nil)
                  (menu-bar-lines . 0) (tool-bar-lines . 0)
                  (tab-bar-lines . 0))
                 (window-parameters (mode-line-format . none))
                 (dedicated . t)
                 ,@alist))))
        (when window
          (let ((frame (window-frame window)))
            (set-face-background 'child-frame-border
                                 (face-foreground 'shadow nil t) frame)
            (set-frame-parameter frame 'auto-hide-function
                                 (lambda ()
                                   (lena-infoview--close-popup frame)))
            (lena-infoview--fit-popup window)
            (if lena-infoview--peek
                ;; Creating a frame selects it.
                (progn (select-frame (window-frame origin) 'norecord)
                       (select-window origin 'norecord)
                       (set-transient-map lena-infoview-peek-map
                                          #'lena-infoview--peek-window))
              (raise-frame frame))
            (add-hook 'window-selection-change-functions
                      #'lena-infoview--prune-popups)
            (add-hook 'post-command-hook #'lena-infoview--prune-popups)))
        window))))

;;;; Descriptions:

(defconst lena-infoview-help-buffer-name "*Lena Help*"
  "Name of the buffer that describes subterms of the infoview.")

(cl-defstruct (lena-infoview--page (:constructor lena-infoview--page-create)
                                   (:copier nil))
  "The description of a subterm in the help buffer."
  handle                                ; RPC handle of its references
  info                                  ; result of `infoToInteractive'
  owner                                 ; owner of the references in INFO
  status                                ; diff status of the subterm
  source                                ; marker where the goals were asked
  hover)                                ; Lean's hover, for a Lean buffer

(defvar lena-infoview--pages nil
  "Descriptions whose references are kept, newest first.")

(defun lena-infoview--handle-marker (handle)
  "Return a marker at the position that HANDLE was opened at, or nil."
  (let ((buffer (lena-rpc-handle-buffer handle)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((position (plist-get (lena-rpc-handle-position handle)
                                   :position)))
          (copy-marker (car (eglot-range-region
                             (list :start position :end position)))))))))

(defun lena-infoview--location (buffer pos)
  "Describe position POS in BUFFER as BUFFER:LINE:COLUMN."
  (with-current-buffer buffer
    (save-excursion
      (goto-char pos)
      (format "%s:%d:%d" (buffer-name) (line-number-at-pos)
              (current-column)))))

(defun lena-infoview--live-handle ()
  "Return the RPC handle of the current buffer, if it can still be used.
Signal a user error otherwise."
  (let ((handle lena-infoview--handle))
    (unless (and handle (lena-rpc-handle-live-p handle)
                 (buffer-live-p (lena-rpc-handle-buffer handle)))
      (user-error "The Lean session of these goals has ended; \
describe the subterm again from the infoview"))
    handle))

(defun lena-infoview--failure-message (error)
  "Return a message for ERROR of a call about a subterm."
  (let ((code (lena-rpc-error-code error)))
    (if (or (eql code -32602)           ; invalid params: a dead reference
            (lena-rpc-dead-code-p code))
        "Lean no longer knows this subterm; \
describe it again from the infoview"
      (format "Lean could not look up this subterm: %s"
              (or (plist-get error :message) error)))))

(defun lena-infoview--decorate (nodes offset)
  "Make NODES, rendered at OFFSET in the current buffer, react to input.
Their extents are moved by OFFSET, to buffer positions.  Each gets an
overlay with `mouse-face' and the keymap `lena-infoview-node-map'.
Overlays rather than text properties, because nodes nest, and because
text properties also apply just after their end."
  (dolist (node nodes)
    (cl-incf (lena-render-node-beg node) offset)
    (cl-incf (lena-render-node-end node) offset)
    (let ((overlay (make-overlay (lena-render-node-beg node)
                                 (lena-render-node-end node))))
      (overlay-put overlay 'mouse-face 'highlight)
      (overlay-put overlay 'help-echo #'lena-infoview--node-help-echo)
      (overlay-put overlay 'keymap lena-infoview-node-map)
      (overlay-put overlay 'lena-infoview-node t))))

(defun lena-infoview--insert-documentation (doc)
  "Insert DOC, documentation, and a newline, indenting wrapped lines.
A wrapped line of a list item, say, continues under its text.  Unlike
`visual-wrap-prefix-mode', this leaves the terms around alone, whose
continuations are indented further."
  (let ((beg (point)))
    (insert doc "\n")
    (save-excursion
      (visual-wrap-prefix-function beg (point)))))

(defun lena-infoview--insert-source-page (page)
  "Insert the description PAGE of a position in a Lena buffer.
That is Lean's hover, then the expected type, whose subterms can be
described in turn."
  (let* ((contents (plist-get (lena-infoview--page-hover page) :contents))
         (hover (and contents (lena-infoview--format-markup contents)))
         (type (plist-get (lena-infoview--page-info page) :type)))
    (when (and hover (not (string-empty-p hover)))
      (lena-infoview--insert-documentation hover)
      (when type (insert "\n")))
    (when type
      (insert (propertize "Expected type" 'face 'lena-render-heading) "\n")
      (let ((start (point))
            (rendered (lena-render-info (list :type type))))
        (insert (lena-render-result-text rendered) "\n")
        (lena-infoview--decorate (lena-render-result-nodes rendered)
                                 (1- start))))))

(defun lena-infoview--insert-page (page &optional popup)
  "Insert the description PAGE at point in the help buffer.
POPUP non-nil means that a popup shows it, next to what it describes."
  (if (lena-infoview--page-hover page)
      (lena-infoview--insert-source-page page)
    (lena-infoview--insert-infoview-page page popup)))

(defun lena-infoview--insert-infoview-page (page &optional popup)
  "Insert the description PAGE of a subterm of the infoview.
Unless POPUP, say where the goals were asked, as a popup shows that by
where it is."
  (let* ((info (lena-infoview--page-info page))
         (rendered (lena-render-info info))
         (start (point))
         (source (lena-infoview--page-source page)))
    (insert (lena-render-result-text rendered) "\n")
    (lena-infoview--decorate (lena-render-result-nodes rendered)
                             (1- start))
    (when-let* ((doc (lena-infoview--docstring info)))
      (insert "\n")
      (lena-infoview--insert-documentation doc))
    (when-let* ((note (lena-infoview--diff-note
                       (lena-infoview--page-status page))))
      (insert "\n" note "\n"))
    (when (and source (marker-buffer source) (not popup))
      (insert "\nFrom the goals at ")
      (insert-text-button (lena-infoview--location (marker-buffer source) source)
                          'action (lambda (_)
                                    (pop-to-buffer (marker-buffer source))
                                    (goto-char source))
                          'help-echo "mouse-1, RET: go there")
      (insert ".\n"))))

(define-derived-mode lena-infoview-help-mode help-mode "Lena Help"
  "Major mode of the descriptions of subterms of Lena's infoview.
The subterms shown can be described in turn with \\<lena-infoview-node-map>\\[lena-infoview-describe] or a click.
In a window, Help's history commands go back and forth; a popup shows
one description.  \\[xref-find-definitions] goes to the definition of a subterm.

\\{lena-infoview-help-mode-map}"
  (setq-local truncate-lines nil
              word-wrap t
              ;; No hollow cursor in a popup peeked at.
              cursor-in-non-selected-windows nil
              ;; Wrapped lines are indented instead.
              fringe-indicator-alist
              (cons '(continuation nil nil) fringe-indicator-alist))
  (lena-infoview-hover-setup)
  (add-hook 'kill-buffer-hook #'lena-infoview--release-buffer-pages nil t))

;; Only in a popup: in a window, the key is left to others, as to Doom
;; Emacs, which closes its popup windows with it.
(keymap-set lena-infoview-help-mode-map "<remap> <keyboard-quit>"
            '(menu-item "" lena-infoview-quit-popups
                        :filter lena-infoview--popup-key))

(defun lena-infoview--help-buffer (&optional level)
  "Return the help buffer of LEVEL, by default 1, creating it if needed.
Stacked popups show the levels above 1."
  (let* ((level (or level 1))
         (name (if (= level 1)
                   lena-infoview-help-buffer-name
                 (format "%s<%d>" lena-infoview-help-buffer-name level))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (lena-infoview-help-mode)
          (setq lena-infoview--help-level level)
          (current-buffer)))))

(defun lena-infoview--target-buffer ()
  "Return where a description asked for in this buffer is shown.
From a popup, the level of the next help buffer, for a popup on top of
it; from another
help buffer, that buffer; and from elsewhere, nil, for the first.  The
help buffer of a level is only made once there is something to show."
  (cond ((not (derived-mode-p 'lena-infoview-help-mode)) nil)
        ((lena-infoview--popup-p) (1+ lena-infoview--help-level))
        (t (current-buffer))))

(defun lena-infoview--reachable-pages (&optional except)
  "Return the descriptions that help buffers show or can go back to.
Leave out the help buffer EXCEPT."
  (mapcan (lambda (buffer)
            (unless (eq buffer except)
              (with-current-buffer buffer
                (seq-filter #'lena-infoview--page-p
                            (flatten-tree (list help-xref-stack-item
                                                help-xref-stack
                                                help-xref-forward-stack))))))
          (seq-filter (lambda (buffer)
                        (eq (buffer-local-value 'major-mode buffer)
                            'lena-infoview-help-mode))
                      (buffer-list))))

(defun lena-infoview--release-page (page)
  "Release the references and the marker of the description PAGE."
  (lena-rpc-owner-release (lena-infoview--page-owner page))
  (when-let* ((source (lena-infoview--page-source page)))
    (set-marker source nil)))

(defun lena-infoview--release-pages (&optional except)
  "Release the references of descriptions that history cannot lead to.
Leave out the history of the help buffer EXCEPT, which is going away."
  (let ((reachable (lena-infoview--reachable-pages except)))
    (setq lena-infoview--pages
          (seq-filter (lambda (page)
                        (or (memq page reachable)
                            (ignore (lena-infoview--release-page page))))
                      lena-infoview--pages))))

(defun lena-infoview--release-buffer-pages ()
  "Release the references that only the current help buffer could reach.
Run when it is killed."
  (lena-infoview--release-pages (current-buffer)))

(defun lena-infoview--show-page (page &optional interactive buffer)
  "Show the description PAGE in the help buffer BUFFER, or the first.
BUFFER may also be the level of a help buffer, see
`lena-infoview--target-buffer'.  INTERACTIVE is non-nil if a command
asked for it, rather than the history.  This is the function of PAGE's
items in the history."
  (let ((buffer (cond ((buffer-live-p buffer) buffer)
                      ((natnump buffer) (lena-infoview--help-buffer buffer))
                      (t (lena-infoview--help-buffer)))))
    (with-current-buffer buffer
      (when (lena-infoview--popups-p)
        ;; A popup shows one description; those below it lead back.
        (setq help-xref-stack nil
              help-xref-forward-stack nil
              help-xref-stack-item nil))
      ;; `help-setup-xref' records the history of the buffer that
      ;; `help-buffer' names: this one, while it is current and followed.
      (let ((help-xref-following t))
        (help-setup-xref (list #'lena-infoview--show-page page nil buffer)
                         interactive)))
    (let* ((action lena-infoview-help-display-action)
           (display-buffer-overriding-action
            (or action display-buffer-overriding-action))
           ;; A popup is selected unless only peeked at, and closes
           ;; once left.
           (help-window-select
            (if (lena-infoview--popups-p)
                (not lena-infoview--peek)
              help-window-select)))
      (with-help-window buffer
        (with-current-buffer standard-output
          (lena-infoview--insert-page page (lena-infoview--popups-p))
          (setq lena-infoview--handle (lena-infoview--page-handle page)
                lena-infoview--info-cache nil
                lena-infoview--tooltip-node nil))))
    (when (lena-infoview--popups-p)
      (lena-infoview--trim-popup buffer)))
  (lena-infoview--release-pages))

(defun lena-infoview--trim-popup (buffer)
  "Fit the popup showing BUFFER to its text, without a last empty line.
Help ends the text with a newline, which would pad the popup."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (delete-region (progn (skip-chars-backward "\n") (point))
                       (point-max)))))
  (when-let* ((window (get-buffer-window buffer t))
              ((lena-infoview--popup-p (window-frame window))))
    (lena-infoview--fit-popup window)))

(defvar lena-infoview--return nil
  "Where to return when the help window closes, as (HELP . WINDOW).
HELP is the window showing a description, WINDOW the one it was asked
from.")

(defun lena-infoview--return-from-help (_frame)
  "Select the window that asked for a description, after its help closed.
Only if the help window was selected when it closed.  Emacs's own
`quit-window' returns there by itself, but Doom Emacs closes popups with
`delete-window', which selects the most recently used window that is
not dedicated, so never the infoview, a side window.  Run from
`window-selection-change-functions' while a description is shown."
  (pcase-let ((`(,help . ,origin) lena-infoview--return))
    (unless (and (window-live-p help)
                 (eq (window-buffer help)
                     (get-buffer lena-infoview-help-buffer-name)))
      (setq lena-infoview--return nil)
      (remove-hook 'window-selection-change-functions
                   #'lena-infoview--return-from-help)
      (when (and (eq (old-selected-window) help)
                 (window-live-p origin)
                 (not (eq (selected-window) origin)))
        (select-window origin)))))

(defun lena-infoview--return-after-help (origin)
  "Return to ORIGIN once the help window, now showing a description, closes.
ORIGIN is the window that asked for the description."
  (when-let* ((help (get-buffer-window lena-infoview-help-buffer-name t)))
    ;; A description asked for from another keeps the way back.
    (unless (eq help origin)
      (setq lena-infoview--return (cons help origin))
      (add-hook 'window-selection-change-functions
                #'lena-infoview--return-from-help))))

(defun lena-infoview-describe (&optional pos select)
  "Describe the subterm at POS, or point, in a help buffer.
Show it with all its arguments made explicit, its type, its
documentation, and how the tactic at point changes it.  The subterms in
the description can be described in turn.

In a popup, see `lena-infoview-help-display-action', point stays where
it is until the subterm is described again, which selects the popup, or
SELECT, the prefix argument, is non-nil."
  (interactive (list nil current-prefix-arg))
  (let* ((node (or (lena-render-node-at (or pos (point)))
                   (user-error "No subterm at point")))
         (peeked (lena-infoview--peeked-popup)))
    (if peeked
        (lena-infoview--enter-popup peeked)
      (lena-infoview--describe node select))))

(defun lena-infoview--show-description (page peek dismissals origin target)
  "Show PAGE, asked for from the window ORIGIN, in TARGET.
TARGET is as `lena-infoview--show-page' takes it.  Release the
references of PAGE instead if popups were dismissed since, when
`lena-infoview--dismissals' was DISMISSALS, or if PEEK, as
`lena-infoview--peek', is no longer asked for, as when point moved on."
  (if (not (and (= dismissals lena-infoview--dismissals)
                (or (not peek) (lena-infoview--peek-at-point-p peek))))
      (lena-rpc-owner-release (lena-infoview--page-owner page))
    (let ((lena-infoview--peek peek))
      (push page lena-infoview--pages)
      (lena-infoview--show-page page t target)
      (lena-infoview--return-after-help origin))))

(defun lena-infoview--describe (node select)
  "Describe NODE, see `lena-infoview-describe' for SELECT."
  (let* ((handle (lena-infoview--live-handle))
         (owner (lena-rpc-make-owner))
         (origin (selected-window))
         (target (lena-infoview--target-buffer))
         (peek (and (not select) (lena-infoview--popups-p)
                    (lena-infoview--peek-here)))
         (dismissals lena-infoview--dismissals))
    (add-hook 'post-command-hook #'lena-infoview--note-dismissal)
    (lena-rpc-info-to-interactive
     handle (lena-render-node-info node)
     (lambda (info)
       (if (not info)
           (lena-rpc-owner-release owner)
         (lena-infoview--show-description
          (lena-infoview--page-create
           :handle handle :info info :owner owner
           :status (lena-render-node-diff-status node)
           :source (lena-infoview--handle-marker handle))
          peek dismissals origin target)))
     :owner owner :slot 'infoview-describe
     :failure (lambda (error)
                (message "%s" (lena-infoview--failure-message error))))))

(defun lena-infoview-describe-at-mouse (event)
  "Describe the subterm clicked on with EVENT in a help buffer."
  (interactive "e")
  (mouse-set-point event)
  (lena-infoview-describe))

;;;; In Lena buffers:

(defun lena-infoview--hover (success)
  "Ask Lean for its hover at point, and call SUCCESS with it or nil."
  (jsonrpc-async-request
   (lena-eglot-server-or-lose) :textDocument/hover
   (lena-eglot-compat-position-params)
   :success-fn (lambda (hover) (funcall success hover))
   :error-fn (lambda (_) (funcall success nil))
   :timeout-fn (lambda () (funcall success nil))))

(defun lena-describe-at-point (&optional select)
  "Describe what is at point in a Lena buffer.
Show Lean's hover, the signature and documentation of the name or the
tactic at point, and below it the type that Lean expects of the term
there, whose subterms can be described in turn.  Show it as
`lena-infoview-describe' shows descriptions, see there for SELECT.
Without Lean, show the documentation buffer of ElDoc instead."
  (interactive "P")
  (cond
   ((not (eglot-managed-p)) (call-interactively #'eldoc-doc-buffer))
   ((lena-infoview--peeked-popup)
    (lena-infoview--enter-popup (lena-infoview--peeked-popup)))
   (t
    (let* ((buffer (current-buffer))
           (origin (selected-window))
           (handle (lena-rpc-open (point)))
           (owner (lena-rpc-make-owner))
           (target (lena-infoview--target-buffer))
           (peek (and (not select) (lena-infoview--popups-p)
                      (lena-infoview--peek-here)))
           (dismissals lena-infoview--dismissals)
           (hover 'pending)
           (goal 'pending))
      (add-hook 'post-command-hook #'lena-infoview--note-dismissal)
      (cl-flet
          ((finish ()
             (cond
              ((or (eq hover 'pending) (eq goal 'pending)))
              ;; Both answers are in, but the buffer is gone.
              ((not (buffer-live-p buffer))
               (lena-rpc-owner-release owner))
              ((not (or hover goal))
               (lena-rpc-owner-release owner)
               (message "Lean has nothing to say about this"))
              (t
               (lena-infoview--show-description
                (lena-infoview--page-create
                 :handle handle :info goal :owner owner
                 :hover (or hover '(:contents "")))
                peek dismissals origin target)))))
        (lena-infoview--hover (lambda (result) (setq hover result) (finish)))
        (lena-rpc-get-interactive-term-goal
         handle (lambda (result) (setq goal result) (finish))
         :owner owner :slot 'describe-term-goal
         :failure (lambda (_) (setq goal nil) (finish))))))))

(defvar-keymap lena-infoview-node-map
  :doc "Keymap of the subterms in the infoview and in their descriptions."
  "RET" #'lena-infoview-describe
  "<mouse-2>" #'lena-infoview-describe-at-mouse
  "<follow-link>" 'mouse-face
  "<remap> <display-local-help>" #'lena-infoview-describe)

;;;; Definitions:

(defun lena-infoview--xref-backend ()
  "Return the xref backend for the subterm at point, if there is one."
  (and (lena-render-node-at (point)) 'lena-infoview))

(cl-defmethod xref-backend-identifier-at-point
  ((_backend (eql lena-infoview)))
  "Return the text of the subterm at point, carrying its node."
  (when-let* ((node (lena-render-node-at (point))))
    (propertize (truncate-string-to-width
                 (replace-regexp-in-string
                  "[ \n]+" " " (buffer-substring-no-properties
                                (lena-render-node-beg node)
                                (lena-render-node-end node)))
                 60 nil nil "…")
                'lena-node node)))

(cl-defmethod xref-backend-identifier-completion-table
  ((_backend (eql lena-infoview)))
  "Return nil: subterms cannot be completed, only taken from point."
  nil)

(defun lena-infoview--xref-item (link)
  "Return the xref item for LINK, an LSP `LocationLink', in a list.
Return nil if the target file cannot be read."
  (let* ((file (eglot-uri-to-path (plist-get link :targetUri)))
         (range (or (plist-get link :targetSelectionRange)
                    (plist-get link :targetRange)))
         (visiting (find-buffer-visiting file)))
    (cl-flet ((locate ()
                ;; In the target's buffer, so that columns, which LSP
                ;; counts in UTF-16 code units, are converted as Eglot
                ;; does.
                (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char (car (eglot-range-region range)))
                    (xref-make (string-trim (buffer-substring-no-properties
                                             (line-beginning-position)
                                             (line-end-position)))
                               (xref-make-file-location
                                file (line-number-at-pos)
                                (- (point) (line-beginning-position))))))))
      (cond (visiting (list (with-current-buffer visiting (locate))))
            ((file-readable-p file)
             (with-temp-buffer
               (insert-file-contents file)
               (list (locate))))))))

(cl-defmethod xref-backend-definitions
  ((_backend (eql lena-infoview)) identifier)
  "Return xref items for the definitions of the subterm IDENTIFIER."
  (let ((node (or (get-text-property 0 'lena-node identifier)
                  ;; Doom Emacs may pass the text without properties.
                  (lena-render-node-at (point))
                  (user-error "No subterm at point"))))
    (mapcan #'lena-infoview--xref-item
            (condition-case error
                (lena-rpc-call-sync (lena-infoview--live-handle)
                                    "Lean.Widget.getGoToLocation"
                                    (list :kind "definition"
                                          :info (lena-render-node-info node))
                                    :retry nil)
              (lena-rpc-error
               (user-error "%s" (lena-infoview--failure-message
                                 (nth 2 error))))))))

;;;; Doom Emacs:

(defvar +lookup-documentation-functions)
(defvar doom-escape-hook)

(defun lena-infoview--escape-popup ()
  "Close the popups of descriptions, for Doom's `ESC'.
Doom's own popups are windows; its `ESC' does not close child frames."
  (when (or (lena-infoview--popup-p) (lena-infoview--peek-window))
    (lena-infoview-close-popups)
    t))

(defun lena-infoview--lookup-documentation (_identifier)
  "Describe the subterm at point, for Doom Emacs' `+lookup/documentation'.
Return `deferred': the description is shown once Lean answers, and
lookup must leave the windows alone until then."
  (when (lena-render-node-at (point))
    (lena-infoview-describe)
    'deferred))

;;;; Setup:

(defun lena-infoview-popup-setup ()
  "Make the keys for popups described from the current buffer reach them.
\[scroll-other-window] scrolls a popup peeked at, and so does Doom
Emacs' `ESC' close it."
  (setq-local other-window-scroll-default #'lena-infoview--scroll-window)
  (when (boundp 'doom-escape-hook)
    (add-hook 'doom-escape-hook #'lena-infoview--escape-popup nil t)))

(defun lena-infoview-hover-setup ()
  "Make the subterms shown in the current buffer report on themselves."
  (add-hook 'eldoc-documentation-functions #'lena-infoview-eldoc-function
            nil t)
  ;; As quick as in Lena buffers.
  (when lena-eldoc-idle-delay
    (setq-local eldoc-idle-delay lena-eldoc-idle-delay))
  (add-hook 'xref-backend-functions #'lena-infoview--xref-backend nil t)
  (lena-infoview-popup-setup)
  ;; Only with Doom's lookup module loaded: adding to the hook would
  ;; define it, and the module's own definition would not take effect.
  (when (boundp '+lookup-documentation-functions)
    (add-hook '+lookup-documentation-functions
              #'lena-infoview--lookup-documentation nil t))
  (when (bound-and-true-p global-eldoc-mode)
    (eldoc-mode)))

(defun lena-infoview-hover-reset (handle)
  "Forget what was found out about the nodes shown so far.
HANDLE is the RPC handle of the references shown from now on."
  (setq lena-infoview--handle handle
        lena-infoview--info-cache nil
        lena-infoview--tooltip-node nil)
  ;; The subterms that popups were peeked at from here are gone.
  (dolist (frame (frame-list))
    (pcase (frame-parameter frame 'lena-infoview-peek)
      (`(,window . ,_)
       (when (or (not (window-live-p window))
                 (eq (window-buffer window) (current-buffer)))
         (lena-infoview--delete-popup frame))))))

(provide 'lena-infoview-hover)

;;; lena-infoview-hover.el ends here
