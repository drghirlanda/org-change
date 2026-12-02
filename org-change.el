;;; org-change.el --- Annotate changes in text files -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2026 Stefano Ghirlanda

;; Version: 0.20.0
;; Package-Requires: ((emacs "29.1"))
;; URL: https://github.com/drghirlanda/org-change
;; Keywords: wp, convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; org-change is a minor mode to annotate changes in text files using
;; a custom markup syntax: {!new text!}{!old text!}.  It works in any
;; major mode.  Mark additions with org-change-add (C-` a), deletions
;; with org-change-delete (C-` d), and replacements with
;; org-change-replace (C-` r).  Accept or reject changes with
;; org-change-accept (C-` k) and org-change-reject (C-` x), or with
;; C-` K and C-` X to move to the next change as well.  Comment
;; on a change with org-change-comment (C-` c).  Highlight a span and
;; comment on it, without proposing a change, with
;; org-change-annotate (C-` m).  Move between changes
;; with org-change-next-change (C-` n) and
;; org-change-previous-change (C-` p).  Count them with
;; org-change-info (C-` i), or list them in a side window with
;; org-change-overview (C-` o).  Attribute changes to authors with
;; org-change-author (set it with org-change-set-author), review one
;; author at a time in the overview, and accept or reject a whole
;; author's changes with org-change-accept-by-author and
;; org-change-reject-by-author.  Press C-` h for a summary of the key
;; bindings.  Generate change markup from
;; two versions of a document with org-change-from-diff.  When
;; used in org-mode, LaTeX, HTML, and plain text export are
;; available.  To change
;; key bindings and other settings, run M-x customize-group RET
;; org-change.  More information at the package URL.

;;; Code:

;; Customization group and options (defined early so functions can use them)

(defgroup org-change nil
  "Customization options for Org Change."
  :group 'wp)

(defcustom org-change-show-deleted nil
  "If non-nil, show deleted/replaced text alongside new text.

The deleted/replaced text is shown in the face
 `org-change-deleted-face', which defaults to gray and can also
 be customized."
  :type 'boolean
  :group 'org-change)

(defcustom org-change-deleted-marker "✗"
  "Placeholder for deleted text."
  :type 'string
  :group 'org-change)

(defcustom org-change-deleted-space "-"
  "String shown in place of each space in displayed deleted text.
When `org-change-show-deleted' is on, the deleted text is shown
next to the change.  Its spaces are otherwise easy to miss, so
each is displayed as this string.  Only the display is affected;
the buffer text is unchanged."
  :type 'string
  :group 'org-change)

(defcustom org-change-author nil
  "Identifier of the current author, or nil.
When non-nil, changes you create are attributed to this author: it
is stored as an @-prefixed token in the change's comment.  Look up
the author's name and color in `org-change-authors'."
  :type '(choice (const :tag "No author" nil) string)
  :group 'org-change)

(defcustom org-change-authors nil
  "Registry of change authors.
Each entry is (ID :name NAME :color COLOR), where ID is the short
identifier stored in changes (see `org-change-author'), NAME is a
readable name, and COLOR names a color known to both Emacs and, for
LaTeX export, the xcolor package (for example \"blue\" or \"red\").
The color tints the author's changes in the buffer and is used on
export."
  :type '(alist :key-type string
		:value-type (plist :options ((:name string) (:color string))))
  :group 'org-change)

(defcustom org-change-add-key (kbd "C-` a")
  "Keybinding for `org-change-add'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-delete-key (kbd "C-` d")
  "Keybinding for `org-change-delete'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-kill-key (kbd "C-` w")
  "Keybinding for `org-change-kill'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-yank-key (kbd "C-` y")
  "Keybinding for `org-change-yank'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-replace-key (kbd "C-` r")
  "Keybinding for `org-change-replace'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-accept-key (kbd "C-` k")
  "Keybinding for `org-change-accept'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-reject-key (kbd "C-` x")
  "Keybinding for `org-change-reject'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-accept-and-next-key (kbd "C-` K")
  "Keybinding for `org-change-accept-and-next'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-reject-and-next-key (kbd "C-` X")
  "Keybinding for `org-change-reject-and-next'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-accept-reject-all-key (kbd "C-` b")
  "Keybinding for `org-change-accept-reject-all'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-fontify-key (kbd "C-` f")
  "Keybinding for `org-change-fontify'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-comment-key (kbd "C-` c")
  "Keybinding for `org-change-comment'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-annotate-key (kbd "C-` m")
  "Keybinding for `org-change-annotate'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-next-key (kbd "C-` n")
  "Keybinding for `org-change-next-change'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-previous-key (kbd "C-` p")
  "Keybinding for `org-change-previous-change'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-overview-key (kbd "C-` o")
  "Keybinding for `org-change-overview'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-info-key (kbd "C-` i")
  "Keybinding for `org-change-info'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-help-key (kbd "C-` h")
  "Keybinding for `org-change-help'."
  :type 'key-sequence
  :group 'org-change)

(defcustom org-change-abort-key (kbd "C-` g")
  "Keybinding for `org-change-abort-edit'."
  :type 'key-sequence
  :group 'org-change)

(defface org-change-added-face
  '((t (:background "#bfe6b0" :foreground "#173d12" :underline nil)))
  "Face for added or changed text.
A soft green highlight, like a marker over changed text.
Renamed from `org-change-link-face' in version 0.19."
  :group 'org-change)

(defface org-change-deleted-face
  '((t (:foreground "gray")))
  "Face for Org Change deleted/replaced text."
  :group 'org-change)

(defface org-change-annotation-face
  '((t (:background "#ffe98a" :foreground "#4a3a00")))
  "Face for notes: text highlighted by `org-change-annotate'.
A soft yellow highlight, like a marker over an annotated span."
  :group 'org-change)

(defface org-change-comment-face
  '((t (:inherit org-change-annotation-face :slant italic)))
  "Face for the comment shown after a change or annotation.
Inherits `org-change-annotation-face', so a note reads the same
yellow whether it stands on its own or trails a change."
  :group 'org-change)

(defcustom org-change-overview-width 40
  "Width, in columns, of the side window `org-change-overview' opens."
  :type 'integer
  :group 'org-change)

(defcustom org-change-overview-side 'right
  "Side of the frame `org-change-overview' opens its window on."
  :type '(choice (const left) (const right) (const top) (const bottom))
  :group 'org-change)

(defcustom org-change-face 'org-change-added-face
  "Face for changed (added or replacement) text."
  :type 'face
  :group 'org-change)

;; Internal variables

(defvar org-change-mode)  ; defined by define-minor-mode below

(defvar org-change--extra-space-pos nil
  "Marker at the space inserted as a typing placeholder, or nil.")

;; Regexp to match change markup: {!new!}{!old!} with optional {!comment!}
;; Group 1 = new text, Group 2 = old text, Group 3 = comment (optional)
(defvar org-change--regexp
  "{!\\(\\(?:.\\|\n\\)*?\\)!}{!\\(\\(?:.\\|\n\\)*?\\)!}\\(?:{!\\(\\(?:.\\|\n\\)*?\\)!}\\)?"
  "Regexp to match change markup.")

(defvar org-change--pair-regexp
  "{!\\(\\(?:.\\|\n\\)*?\\)!}{!\\(\\(?:.\\|\n\\)*?\\)!}"
  "Regexp to match change markup without its optional comment.")

(defvar org-change--comment-regexp
  "{!\\(\\(?:.\\|\n\\)*?\\)!}"
  "Regexp to match the comment part of change markup.")

(defconst org-change--empty-markup "{!!}{!!}"
  "Markup of a change with neither new nor old text.")

(defun org-change--search-forward (&optional bound noerror)
  "Search forward for the next change, like `re-search-forward'.
Match data is set as for `org-change--regexp'.

Resolves the ambiguity between a comment and a directly following
change.  Change markup is a pair `{!new!}{!old!}', so the third
`{!...!}' group in `{!a!}{!b!}{!c!}' could be either a comment of
the first pair or the start of a second pair.  A lone trailing
group is a comment; a group that is itself followed by another
`{!...!}' group belongs to the next change.  Without this,
`{!a!}{!b!}{!c!}{!d!}' would be misread as one change whose
comment is `c', swallowing the `{!c!}{!d!}' change and leaving a
stray `{!d!}'."
  (when (re-search-forward org-change--regexp bound noerror)
    (when (and (match-beginning 3)
	       (save-excursion
		 (goto-char (match-end 0))
		 (looking-at-p org-change--comment-regexp)))
      ;; The captured comment is really the next change's new text.
      ;; Re-match the pair alone, so the comment stays with its change.
      (goto-char (match-beginning 0))
      (re-search-forward org-change--pair-regexp bound noerror))
    t))

(defun org-change--encode (text)
  "Escape the change delimiters `{!' and `!}' inside TEXT.
Content selected for a change may itself contain the delimiter
sequences.  A backslash is inserted to break the two-character
adjacency the parser scans for, so `{!' becomes `{\\!' and `!}'
becomes `!\\}'.  Only those exact sequences are touched; every
other backslash is left alone, so LaTeX such as \\=\\(a=1\\=\\) inside a
change survives unchanged.  `org-change--decode' reverses this."
  (string-replace "!}" "!\\}"
		  (string-replace "{!" "{\\!" text)))

(defun org-change--decode (text)
  "Undo `org-change--encode' on TEXT, restoring `{!' and `!}'."
  (string-replace "{\\!" "{!"
		  (string-replace "!\\}" "!}" text)))

;;; Authors

(defun org-change--split-comment (comment)
  "Split COMMENT into a (AUTHOR . TEXT) cons.
A leading @ID token names the author of the change; the rest,
trimmed, is the comment text.  With no @ID token AUTHOR is nil and
TEXT is COMMENT unchanged."
  (if (string-match
       "\\`@\\([[:alnum:]_-]+\\)\\(?:[ \t]+\\(\\(?:.\\|\n\\)*\\)\\)?\\'"
       comment)
      (cons (match-string 1 comment) (or (match-string 2 comment) ""))
    (cons nil comment)))

(defun org-change--join-comment (author note)
  "Build a comment string from AUTHOR (or nil) and NOTE.
The inverse of `org-change--split-comment'."
  (cond ((and author (not (equal note ""))) (format "@%s %s" author note))
	(author (format "@%s" author))
	(t note)))

(defun org-change--comment-display (author note)
  "Return the text shown after a change for AUTHOR and NOTE.
Combined as \"AUTHOR: NOTE\", so the author is legible without
relying on color; either part may be absent."
  (cond ((and author (not (equal note ""))) (format "%s: %s" author note))
	(author author)
	(t note)))

(defun org-change--author-markup ()
  "Return comment markup stamping the current author, or an empty string.
Empty when `org-change-author' is nil or blank."
  (if (and org-change-author (not (string-empty-p org-change-author)))
      (format "{!@%s!}" (org-change--encode org-change-author))
    ""))

(defun org-change--change-face (author)
  "Return the face for a change made by AUTHOR (a string or nil).
When AUTHOR has a color in `org-change-authors', tint the text with
it; otherwise use `org-change-face'."
  (let ((color (and author
		    (plist-get (cdr (assoc author org-change-authors)) :color))))
    (if color
	(list :inherit org-change-face :foreground color)
      org-change-face)))

(defun org-change--get-region ()
  "Return content of active region or nil."
  (when (use-region-p)
    (buffer-substring-no-properties
     (region-beginning)
     (region-end))))

;;; Overlay-based display

(defun org-change--remove-overlays (&optional rbeg rend)
  "Remove all org-change overlays in region RBEG to REND."
  (let ((rbeg (or rbeg (point-min)))
	(rend (or rend (point-max))))
    (remove-overlays rbeg rend 'org-change-overlay t)
    ;; `remove-overlays' leaves a zero-length overlay sitting exactly at
    ;; REND (such as a comment or deleted-text after-string); delete it
    ;; too, so re-fontifying does not stack a second copy on top.
    (dolist (ov (overlays-in rend rend))
      (when (and (overlay-get ov 'org-change-overlay)
		 (= (overlay-start ov) (overlay-end ov)))
	(delete-overlay ov)))))

(defun org-change--make-overlay (beg end &rest properties)
  "Create an org-change overlay from BEG to END with PROPERTIES."
  (let ((ov (make-overlay beg end nil t nil)))
    (overlay-put ov 'org-change-overlay t)
    (overlay-put ov 'evaporate t)
    (while properties
      (overlay-put ov (pop properties) (pop properties)))
    ov))

(defun org-change--after-string-overlay (pos string)
  "Add an org-change overlay at POS showing STRING after it.
Unlike `org-change--make-overlay', this must not set `evaporate':
the overlay is empty (zero length), and an empty evaporating
overlay is deleted at once.  It is cleaned up by
`org-change--remove-overlays' instead."
  (let ((ov (make-overlay pos pos nil t nil)))
    (overlay-put ov 'org-change-overlay t)
    (overlay-put ov 'after-string string)
    ov))

(defun org-change--deleted-display (text)
  "Return TEXT propertized for display as deleted text.
Spaces become `org-change-deleted-space' so they stay visible;
the result carries `org-change-deleted-face'."
  (propertize
   (replace-regexp-in-string " " org-change-deleted-space text t t)
   'face 'org-change-deleted-face))

(defun org-change--protect (beg end)
  "Make the change markup between BEG and END read-only.
This stops an errant keystroke from deleting a delimiter and
breaking the change syntax.  Only the last character is made
`rear-nonsticky', so text can still be typed just after the run --
appending to a change, or typing on past it -- while insertion
between two protected characters stays blocked: a keystroke cannot
slip into the middle of a highlighted span.  Typing just before
the run is allowed too, as `read-only' is front-nonsticky by
default.  The accept/reject commands bypass all of this by binding
`inhibit-read-only'."
  (when (< beg end)
    (with-silent-modifications
      (let ((inhibit-read-only t))
	(put-text-property beg end 'read-only t)
	(put-text-property (1- end) end 'rear-nonsticky '(read-only))))))

(defun org-change--unprotect (beg end)
  "Remove org-change read-only protection between BEG and END."
  (with-silent-modifications
    (let ((inhibit-read-only t))
      (remove-text-properties beg end '(read-only nil rear-nonsticky nil)))))

(defun org-change-fontify (&optional rbeg rend)
  "Fontify change markup using overlays.
Called automatically when Org Change mode starts.  Optional
arguments RBEG and REND delimit the region to fontify.  If nil,
RBEG is set to buffer beginning and REND to buffer end.

Fontifying the whole buffer can take a while, so it reports
progress in the echo area.  Fontifying a region the caller names
is quick, and stays silent: it happens on every keystroke, and the
echo area is needed for other things."
  (interactive)
  (let ((quiet (or rbeg rend)))
    (setq rbeg (or rbeg (point-min))
	  rend (or rend (point-max)))
    (org-change--remove-overlays rbeg rend)
    (org-change--unprotect rbeg rend)
    (save-excursion
      (goto-char rbeg)
      (while (org-change--search-forward rend t)
	(let* ((full-beg (match-beginning 0))
	       (full-end (match-end 0))
	       (new-text (match-string 1))
	       (old-text (match-string 2))
	       (new-beg (match-beginning 1))
	       (new-end (match-end 1))
	       (open-beg full-beg)        ; {!
	       (open-end (+ full-beg 2))  ; after {!
	       (mid-beg new-end)          ; start of !}{!old!}...
	       (split (org-change--split-comment
		       (org-change--decode (or (match-string 3) ""))))
	       (author (car split))
	       (note (cdr split))
	       (face (org-change--change-face author)))
	  (unless quiet
	    (message "Fontifying changes (%d%%)"
		     (* 100 (/ (float full-end) (point-max)))))
	  ;; Mark the whole change, so `org-change--after-change' can
	  ;; grow its region to cover a change spanning several lines
	  ;; when only one of them is edited.
	  (org-change--make-overlay full-beg full-end
				    'org-change-extent t)
	  (cond
	   ;; Empty change: neither new nor old text.  Show the same
	   ;; placeholder `org-change-add' starts out with, so that typing
	   ;; resumes the addition.  `org-change--cleanup-empty' removes
	   ;; the markup once point leaves it.
	   ((and (equal new-text "") (equal old-text ""))
	    (org-change--make-overlay full-beg full-end
				      'display " "
				      'face 'org-change-added-face))
	   ;; Deletion: new text is empty
	   ((equal new-text "")
	    ;; Hide everything, show deleted marker
	    (org-change--make-overlay full-beg full-end
				      'display org-change-deleted-marker
				      'face face)
	    ;; Nothing here is editable, so protect the whole change.
	    (org-change--protect full-beg full-end)
	    (when org-change-show-deleted
	      ;; Also show old text after the marker
	      (org-change--after-string-overlay
	       full-end
	       (org-change--deleted-display old-text))))
	   ;; Annotation: the two sides are the same text, so there is no
	   ;; change to show.  Highlight the text once and never show the
	   ;; twin, even under `org-change-show-deleted'.  The whole span is
	   ;; read-only: an annotation marks text without modifying it.
	   ((equal new-text old-text)
	    (org-change--make-overlay open-beg open-end 'display "")
	    (org-change--make-overlay new-beg new-end
				      'face 'org-change-annotation-face)
	    (org-change--make-overlay mid-beg full-end 'display "")
	    (org-change--protect full-beg full-end))
	   ;; Addition or replacement: show new text
	   (t
	    ;; Hide {! before new text.  We collapse it to zero width with
	    ;; `display' rather than hiding it with `invisible': Emacs pushes
	    ;; point off any position bordering invisible text, which would
	    ;; make the end of the new text unreachable -- you could not
	    ;; append to it, and word motion would jump past the hidden old
	    ;; text.  A zero-width `display' hides the markup just as well
	    ;; while leaving those boundaries as ordinary editing positions.
	    (org-change--make-overlay open-beg open-end 'display "")
	    ;; Face on new text
	    (org-change--make-overlay new-beg new-end
				      'face face)
	    ;; Hide !}{!old!} and optional {!comment!}
	    (org-change--make-overlay mid-beg full-end 'display "")
	    ;; Protect the markup, leaving the new text between it editable.
	    (org-change--protect open-beg open-end)
	    (org-change--protect mid-beg full-end)
	    (when (and org-change-show-deleted (not (equal old-text "")))
	      ;; Show old text after the change
	      (org-change--after-string-overlay
	       full-end
	       (org-change--deleted-display old-text)))))
	  ;; Show the author and comment, if any, in italic after the
	  ;; change, as "author: note" -- so the author is legible
	  ;; without having to remember which color is whose.
	  (let ((shown (org-change--comment-display author note)))
	    (unless (equal shown "")
	      (org-change--after-string-overlay
	       full-end
	       (propertize (concat " " shown)
			   'face 'org-change-comment-face))))
	  (goto-char full-end))))
    (unless quiet
      (message "Fontifying changes (100%%)"))))

(defun org-change--after-change (beg end _len)
  "Re-fontify around changes after buffer modification.
BEG and END are the modified region boundaries.  The region is
grown to whole lines, and then to the full extent of any change
overlapping it, so editing one line of a change that spans several
lines re-fontifies the whole change rather than truncating it."
  (when org-change-mode
    (save-excursion
      (let ((rbeg (progn (goto-char beg) (line-beginning-position)))
	    (rend (progn (goto-char end) (line-end-position))))
	(dolist (ov (overlays-in rbeg rend))
	  (when (overlay-get ov 'org-change-extent)
	    (setq rbeg (min rbeg (overlay-start ov))
		  rend (max rend (overlay-end ov)))))
	(org-change-fontify rbeg rend)))))

(defun org-change--markup-edge-p ()
  "Non-nil when point sits at the edge of hidden change markup.
Emacs relocates point off any boundary of text hidden by an
`invisible' or zero-width `display' property.  The end of a
change's new text is such a boundary, so once the typing
placeholder is consumed every further keystroke would otherwise
be pushed past the hidden old text into unmarked space.
Recognizing the edge lets `org-change--keep-point' hold point
still for that command."
  (let ((p (point)) (edge nil))
    (dolist (ov (overlays-in (max (point-min) (1- p))
			     (min (point-max) (1+ p))))
      (when (and (overlay-get ov 'org-change-overlay)
		 (or (overlay-get ov 'invisible)
		     (equal (overlay-get ov 'display) ""))
		 (or (= (overlay-start ov) p)
		     (= (overlay-end ov) p)))
	(setq edge t)))
    edge))

(defun org-change--keep-point ()
  "Keep point at a hidden-markup edge, run from `post-command-hook'.
Runs after the command has moved point and before Emacs checks
`disable-point-adjustment', so it catches both typing that leaves
point at an edge and motion that lands on one.  See
`org-change--markup-edge-p' for why this is needed."
  (when (org-change--markup-edge-p)
    (setq disable-point-adjustment t)))

;;; Change creation functions

(defun org-change--consume-region ()
  "Delete the active region, if any, and deactivate the mark.
The mark has to go: once its text has been turned into a change,
a still-active region would make the next accept or reject act on
the region rather than on the change just made."
  (when (use-region-p)
    (delete-region (region-beginning) (region-end))
    (deactivate-mark)))

(defun org-change--mark-change (old-text new-text)
  "Delete region and insert change markup with OLD-TEXT and NEW-TEXT."
  (org-change--consume-region)
  (let ((beg (point)))
    (insert (format "{!%s!}{!%s!}"
		    (org-change--encode new-text)
		    (org-change--encode old-text))
	    (org-change--author-markup))
    (org-change-fontify beg (point))))

(defun org-change-replace ()
  "Mark active region as replaced text.
The region becomes old text and point is placed where you can
type the new text."
  (interactive "")
  (let ((old-text (org-change--get-region)))
    (if (not old-text)
	(user-error "Select text to be replaced")
      (org-change--consume-region)
      (let ((beg (point)))
	(insert (format "{! !}{!%s!}" (org-change--encode old-text))
		(org-change--author-markup))
	(org-change-fontify beg (point))
	;; place point inside the new text, on the space
	(goto-char (+ beg 2))
	(org-change--unfold-at-point)
	(org-change--mark-extra-space)))))

(defun org-change-delete ()
  "Mark active region as deleted text."
  (interactive "")
  (let ((old-text (org-change--get-region)))
    (if (equal old-text nil)
	(user-error "Select text to be deleted")
      (org-change--mark-change old-text ""))))

(defun org-change-annotate ()
  "Highlight the active region and comment on it, without marking a change.
The region's text is stored as both the old and new side of a
change, so accepting and rejecting both keep it exactly as it is:
an annotation points at text without proposing to modify it.  A
comment is prompted for and stamped with the current author; an
empty comment leaves a bare highlight."
  (interactive)
  (let ((text (org-change--get-region)))
    (if (not text)
	(user-error "Select text to annotate")
      (let* ((note (string-trim (read-string "Comment: ")))
	     (author (and org-change-author
			  (not (string-empty-p org-change-author))
			  org-change-author))
	     (comment (org-change--join-comment author note))
	     (markup (if (equal comment "")
			 ""
		       (format "{!%s!}" (org-change--encode comment))))
	     (encoded (org-change--encode text)))
	(org-change--consume-region)
	(let ((beg (point)))
	  (insert (format "{!%s!}{!%s!}" encoded encoded) markup)
	  (org-change-fontify beg (point)))))))

(defun org-change-kill ()
  "Kill (cut) text as a deletion, or the change under point, for moving.
With an active region this works like `\\[kill-region]' but marks
the cut text as a deletion, so `org-change-yank' can re-add it
elsewhere.  With no region it acts on the change under point: its
new text goes on the kill ring and is removed here -- an addition
is taken away entirely, a replacement is left as a deletion of its
old text -- ready to yank where it belongs.  Says so in the echo
area when there is no change at point, or the change has no new
text to move."
  (interactive)
  (if (use-region-p)
      (progn
	(kill-ring-save (region-beginning) (region-end))
	(org-change-delete))
    (org-change--kill-change)))

(defun org-change--kill-change ()
  "Cut the new text of the change under point, for moving.
See `org-change-kill'."
  (let ((change (org-change--at-change)))
    (if (null change)
	(message "No change at point")
      ;; Capture everything from the match data before `--decode', whose
      ;; own string matching would clobber it.
      (let* ((beg (car change))
	     (end (cdr change))
	     (new-raw (match-string-no-properties 1))
	     (old-raw (match-string-no-properties 2))
	     (pair-end (+ (match-end 2) 2))	; just after {!new!}{!old!}
	     (comment (buffer-substring-no-properties pair-end end))
	     (old (org-change--decode old-raw)))
	(if (equal new-raw "")
	    (message "The change here has no new text to move")
	  (kill-new (org-change--decode new-raw))
	  (let ((inhibit-read-only t))
	    (org-change--remove-overlays beg end)
	    (delete-region beg end)
	    (goto-char beg)
	    (if (equal old "")
		;; A pure addition: take it away and close the gap it leaves.
		(org-change--join-whitespace beg)
	      ;; A replacement or deletion keeps its old text marked deleted.
	      (insert (format "{!!}{!%s!}" (org-change--encode old)) comment)
	      (org-change-fontify beg (point))
	      (goto-char beg)))
	  (org-change--overview-update)
	  (message "Change cut onto the kill ring"))))))

(defun org-change-yank ()
  "Yank (paste) text and mark it as an addition.
Used together with `org-change-kill' to move text around."
  (interactive)
  (let ((beg (point)))
    (insert "{!")
    (let ((yank-beg (point)))
      (yank)
      ;; Escape any delimiters in the yanked text in place.
      (let ((text (org-change--encode
		   (buffer-substring-no-properties yank-beg (point)))))
	(delete-region yank-beg (point))
	(insert text)))
    (insert "!}{!!}" (org-change--author-markup))
    (org-change-fontify beg (point))))

(defun org-change-add ()
  "Mark the active region as new text.
If there is no active region, insert an empty addition for typing."
  (interactive "")
  (let ((new-text (or (org-change--get-region) " ")))
    (org-change--consume-region)
    (let ((beg (point)))
      (insert (format "{!%s!}{!!}" (org-change--encode new-text))
	      (org-change--author-markup))
      (org-change-fontify beg (point))
      (when (equal new-text " ")
	;; place point on the space for typing
	(goto-char (+ beg 2))
	(org-change--unfold-at-point)
	(org-change--mark-extra-space)))))

(defun org-change--mark-extra-space ()
  "Record the space at point as a typing placeholder."
  (setq org-change--extra-space-pos (copy-marker (point))))

(defun org-change--erase-extra-space ()
  "Remove the space added by `org-change-add' or `org-change-replace'.
The space is removed only if the character just typed landed on
it.  Typing anywhere else means the placeholder was abandoned, and
the space must be left where it is: deleting a character at point
would eat text the user meant to keep."
  (when (and org-change-mode
	     org-change--extra-space-pos
	     (eq (marker-buffer org-change--extra-space-pos) (current-buffer)))
    (when (and (= (point) (1+ (marker-position org-change--extra-space-pos)))
	       (eq (char-after) ?\s))
      (delete-char 1))
    (org-change--forget-extra-space)))

(defun org-change--forget-extra-space ()
  "Forget the typing placeholder, if any."
  (when org-change--extra-space-pos
    (set-marker org-change--extra-space-pos nil)
    (setq org-change--extra-space-pos nil)))

;;; Cleanup of empty changes

(defun org-change--empty-markup-end (pos)
  "Return the end of the empty change starting at POS, or nil to keep it.
POS is the start of `org-change--empty-markup'.  The end covers a
trailing empty comment, if any.  A change carrying a comment with
text is kept: deleting it would destroy what the user wrote."
  (save-excursion
    (goto-char (+ pos (length org-change--empty-markup)))
    (if (looking-at org-change--comment-regexp)
	(and (equal (match-string 1) "") (match-end 0))
      (point))))

(defun org-change--cleanup-empty ()
  "Delete the empty changes that point is not inside.
An empty change, `{!!}{!!}', says nothing: it is what
`org-change-add' leaves behind when its new text is erased again.
It is kept while point is inside it, so typing resumes the
addition, and deleted as soon as point leaves."
  (when org-change-mode
    (let ((pos (point-marker)))
      (save-excursion
	(goto-char (point-min))
	(while (search-forward org-change--empty-markup nil t)
	  (let* ((beg (match-beginning 0))
		 (end (org-change--empty-markup-end beg)))
	    (when (and end
		       (not (and (> (marker-position pos) beg)
				 (< (marker-position pos) end))))
	      (org-change--remove-overlays beg end)
	      (delete-region beg end)))))
      (set-marker pos nil))))

;;; Accept/reject functions

(defun org-change--at-change ()
  "If point is inside a change, return (BEG . END) of the match.
Also sets match data for `org-change--regexp'."
  (save-excursion
    (let ((pos (point)))
      ;; Scan from the start: a change can be arbitrarily large -- its new
      ;; text may span paragraphs and blank lines -- so its opening `{!'
      ;; may lie far before point.  The scan stops at the first change that
      ;; begins after point, so it only reads as far as it must.
      (goto-char (point-min))
      (catch 'found
	(while (org-change--search-forward nil t)
	  (when (and (<= (match-beginning 0) pos)
		     (>= (match-end 0) pos))
	    (throw 'found (cons (match-beginning 0) (match-end 0))))
	  (when (> (match-beginning 0) pos)
	    (throw 'found nil)))
	nil))))

(defun org-change--apply-change (accept)
  "Accept (ACCEPT is t) or reject (ACCEPT is nil) the change at point.
Point does not move: if it was inside the change, it is put back on
the same spot of the text that replaces it.  Where the two sides of
the change come together, a doubled space is reduced to one, as
`org-change--join-whitespace' explains.  Return the position just after
the text that replaces the change, or nil if there was no change at
point."
  (let ((change-position (org-change--at-change))
	(inhibit-read-only t))
    (when change-position
      (let* ((new-text (org-change--decode (match-string-no-properties 1)))
	     (old-text (org-change--decode (match-string-no-properties 2)))
	     (beg (car change-position))
	     (end (cdr change-position))
	     (text (if accept new-text old-text))
	     ;; How far into the change point sits.  The text shown starts
	     ;; two characters in, past the opening `{!', so that is where
	     ;; the offset is measured from.  Nil when point is elsewhere:
	     ;; then it must not be touched at all.
	     (offset (and (<= beg (point)) (<= (point) end)
			  (min (max 0 (- (point) beg 2))
			       (length text))))
	     (stop nil))
	(org-change--remove-overlays beg end)
	(save-excursion
	  (goto-char beg)
	  (delete-region beg end)
	  (unless (equal text "")
	    (insert text))
	  (setq stop (point)))
	(when offset
	  (goto-char (+ beg offset)))
	;; Join the two seams, the later one first so that the earlier
	;; position stays valid.  `stop' has to be a marker across the join
	;; at `beg', which can delete text before it.  When the change left
	;; no text behind, the two seams are one, and joining it twice would
	;; eat a gap that belongs to the text.
	(let ((stop-marker (copy-marker stop t)))
	  (org-change--join-whitespace stop)
	  (unless (= stop beg)
	    (org-change--join-whitespace beg))
	  (setq stop (marker-position stop-marker))
	  (set-marker stop-marker nil))
	stop))))

(defconst org-change--whitespace " \t\n"
  "The characters `org-change--join-whitespace' treats as a gap.")

(defun org-change--join-whitespace (pos)
  "Close the gap that accepting or rejecting opened at POS.
POS is a seam: what is before it and what is after it used to be
separated by change markup, and each side may end or begin with
whitespace of its own.  Once the markup is gone the two runs sit
next to each other, so one of them has to go: deleting a word
without its spaces would otherwise leave a double space, and
deleting a line without its newlines an empty line.  The wider run
is the one kept, so that a paragraph break survives next to a plain
newline, and the narrower one is deleted.

When only one side carries whitespace nothing was joined and the
text is left alone, which is what keeps indentation, and the runs
an author wrote inside a change, intact."
  (save-excursion
    (goto-char pos)
    (let (before-start after-end)
      (skip-chars-backward org-change--whitespace)
      (setq before-start (point))
      (goto-char pos)
      (skip-chars-forward org-change--whitespace)
      (setq after-end (point))
      (when (and (< before-start pos) (< pos after-end))
	(if (org-change--wider-gap-p
	     (buffer-substring-no-properties before-start pos)
	     (buffer-substring-no-properties pos after-end))
	    (delete-region pos after-end)
	  (delete-region before-start pos))))))

(defun org-change--newlines (string)
  "Return the number of newlines in STRING."
  (- (length string) (length (string-replace "\n" "" string))))

(defun org-change--wider-gap-p (a b)
  "Return non-nil if the gap A is at least as wide as the gap B.
Width is the number of newlines first -- a paragraph break is wider
than a line break, which is wider than a space -- and the length of
the run to settle a tie."
  (let ((na (org-change--newlines a))
	(nb (org-change--newlines b)))
    (or (> na nb)
	(and (= na nb) (>= (length a) (length b))))))

(defun org-change--apply-region (accept rbeg rend)
  "Accept or reject the changes between RBEG and REND.
ACCEPT is as in `org-change--apply-change'.  A change is acted on
when it lies entirely within the region, and also when point is
inside it: the cursor says what you mean, so the change under it
is taken whole even if the region only reaches into it.  Every
other change is left alone.  Return the number of changes acted
on."
  ;; Positions have to be markers: accepting or rejecting shortens or
  ;; lengthens the text, and plain positions would drift.
  (let* ((at-point (org-change--at-change))
	 (end (copy-marker rend t))
	 (point-beg (and at-point (copy-marker (car at-point))))
	 ;; The change under point may start before the region or run past
	 ;; it, so widen the search to take it in.
	 (start (if at-point (min rbeg (car at-point)) rbeg))
	 (limit (copy-marker (if at-point (max rend (cdr at-point)) rend) t))
	 (count 0))
    (save-excursion
      (goto-char start)
      (while (org-change--search-forward limit t)
	(let ((beg (match-beginning 0))
	      (stop (match-end 0)))
	  (if (or (<= stop (marker-position end))
		  (and point-beg (= beg (marker-position point-beg))))
	      (let ((done (progn (goto-char beg)
				 (org-change--apply-change accept))))
		(if done
		    (progn
		      (setq count (1+ count))
		      ;; `org-change--apply-change' leaves point where it was,
		      ;; so step past the replacement by hand.
		      (goto-char done))
		  ;; Should not happen, but never loop forever on it.
		  (goto-char (1+ beg))))
	    (goto-char stop)))))
    (set-marker end nil)
    (set-marker limit nil)
    (when point-beg (set-marker point-beg nil))
    count))

(defun org-change--accept-or-reject (accept)
  "Accept (ACCEPT is t) or reject (ACCEPT is nil) changes.
With an active region, act on every change inside it, and on no
other; otherwise act on the change at point.  An overview open on
this buffer is refreshed, so it never lists a change that is gone."
  (if (use-region-p)
      (let ((count (org-change--apply-region
		    accept (region-beginning) (region-end))))
	(deactivate-mark)
	(message "%d change%s %s"
		 count
		 (if (= count 1) "" "s")
		 (if accept "accepted" "rejected")))
    (unless (org-change--apply-change accept)
      (message "No change at point")))
  (org-change--overview-update))

(defun org-change-accept ()
  "Accept the change at point, or every change in the active region."
  (interactive "")
  (org-change--accept-or-reject t))

(defun org-change-reject ()
  "Reject the change at point, or every change in the active region."
  (interactive "")
  (org-change--accept-or-reject nil))

(defun org-change-set-author ()
  "Set `org-change-author', the id stamped on changes you make.
Completes over `org-change-authors', each shown as its id and name,
with a No author choice to clear the author.  A match is not
required: an id typed on the spot is used as-is, and simply has no
color until you add it to `org-change-authors'."
  (interactive)
  (let* ((alist (append
		 (mapcar (lambda (entry)
			   (cons (org-change--author-label (car entry))
				 (car entry)))
			 org-change-authors)
		 '(("No author" . nil))))
	 (choice (completing-read "Author: " (mapcar #'car alist) nil nil))
	 (id (if (assoc choice alist)
		 (cdr (assoc choice alist))
	       (unless (string-empty-p choice) choice))))
    (setq org-change-author id)
    (message (if id (format "Author set to %s" id) "Author cleared"))))

(defun org-change-accept-and-next ()
  "Accept the change at point, or the region's changes, then move on.
Like `org-change-accept', but afterwards point goes to the next
change, so that a document can be reviewed with one key."
  (interactive "")
  (org-change--accept-or-reject t)
  (org-change-next-change))

(defun org-change-reject-and-next ()
  "Reject the change at point, or the region's changes, then move on.
Like `org-change-reject', but afterwards point goes to the next
change, so that a document can be reviewed with one key."
  (interactive "")
  (org-change--accept-or-reject nil)
  (org-change-next-change))

(defun org-change-accept-reject-all ()
  "Go through all changes, prompting to accept or reject each one.
With an active region, only process changes in the region,
otherwise process the whole buffer."
  (interactive)
  (let* ((beg 1)
	 (end (buffer-end 1)))
    (save-mark-and-excursion
      (when (use-region-p)
	(setq beg (use-region-beginning)
	      end (use-region-end))
	(set-mark end))
      ;; A marker, so that accepting or rejecting a change does not make
      ;; the bound drift over the text that follows.
      (setq end (copy-marker end t))
      (goto-char beg)
      (while (org-change--search-forward end t)
	;; Reveal the change before asking about it, the way navigation
	;; does, so one hidden under a folded heading is not judged blind.
	;; `--reveal' restores the previous reveal on the next call, so the
	;; sweep leaves the outline folded as it found it.  A marker past the
	;; change, so skipping still advances after point moves to reveal.
	(let ((change-beg (match-beginning 0))
	      (after (copy-marker (match-end 0) t)))
	  (goto-char change-beg)
	  (org-change--restore-fold)
	  (org-change--reveal)
	  (let ((answer (read-char "Accept change? [y/n] or SPC to skip, C-g to quit")))
	    (cond
	     ;; Step past the replacement: `org-change--apply-change' leaves
	     ;; point where it was, which would prompt for it again.
	     ((char-equal answer ?y)
	      (goto-char (or (org-change--apply-change t) (point))))
	     ((char-equal answer ?n)
	      (goto-char (or (org-change--apply-change nil) (point))))
	     ((char-equal answer ?\s)	; skip
	      (goto-char after))
	     (t
	      (goto-char change-beg))))
	  (set-marker after nil)))
      (org-change--restore-fold)
      (set-marker end nil)
      (deactivate-mark)
      (org-change--overview-update)))
  (message "No more changes"))

(defun org-change--author-match-p (author)
  "Non-nil if the change just matched belongs to AUTHOR.
AUTHOR is an id string, or the symbol `unattributed' for a change
with no author.  Saves the match data."
  (let ((this (org-change--change-author)))
    (if (eq author 'unattributed)
	(null this)
      (equal this author))))

(defun org-change--count-by-author (author beg end)
  "Return the number of AUTHOR's changes between BEG and END."
  (save-excursion
    (goto-char beg)
    (let ((limit (copy-marker end t)) (count 0))
      (while (org-change--search-forward limit t)
	(when (org-change--author-match-p author)
	  (setq count (1+ count))))
      (set-marker limit nil)
      count)))

(defun org-change--apply-by-author (accept author beg end)
  "Accept or reject AUTHOR's changes between BEG and END.
ACCEPT is as in `org-change--apply-change'.  Return the number of
changes acted on.  Positions are markers, so the text shifting under
the walk does not derail it."
  (let ((limit (copy-marker end t)) (count 0))
    (save-excursion
      (goto-char beg)
      (while (org-change--search-forward limit t)
	(let ((matches (org-change--author-match-p author))
	      (change-beg (match-beginning 0))
	      (stop (match-end 0)))
	  (if matches
	      (let ((done (progn (goto-char change-beg)
				 (org-change--apply-change accept))))
		(if done
		    (progn (setq count (1+ count))
			   ;; `--apply-change' leaves point put; step past
			   ;; the replacement so the walk moves on.
			   (goto-char done))
		  (goto-char (1+ change-beg))))
	    (goto-char stop)))))
    (set-marker limit nil)
    count))

(defun org-change--read-present-author (prompt)
  "Read one of the authors present in the current buffer for PROMPT.
Return an id string, or the symbol `unattributed'.  Signal a
`user-error' when there is nothing to choose."
  (let* ((present (org-change--authors-present))
	 (alist (append
		 (mapcar (lambda (id)
			   (cons (org-change--author-label id) id))
			 (car present))
		 (when (cdr present) '(("(unattributed)" . unattributed))))))
    (unless alist
      (user-error "No changes to select"))
    (cdr (assoc (completing-read prompt (mapcar #'car alist) nil t) alist))))

(defun org-change--by-author (accept)
  "Accept (ACCEPT is t) or reject (ACCEPT is nil) one author's changes.
Acts on the active region if there is one, otherwise the whole
buffer, after confirming how many changes will be affected."
  (let* ((verb (if accept "Accept" "Reject"))
	 (author (org-change--read-present-author
		  (format "%s changes by author: " verb)))
	 (region (use-region-p))
	 (beg (if region (region-beginning) (point-min)))
	 (end (if region (region-end) (point-max)))
	 (count (org-change--count-by-author author beg end)))
    (if (zerop count)
	(message "No changes to %s" (downcase verb))
      (when (y-or-n-p
	     (if (eq author 'unattributed)
		 (format "%s %d unattributed change%s? "
			 verb count (if (= count 1) "" "s"))
	       (format "%s %d change%s by %s? "
		       verb count (if (= count 1) "" "s") author)))
	(let ((done (org-change--apply-by-author accept author beg end)))
	  (when region (deactivate-mark))
	  (org-change--overview-update)
	  (message "%d change%s %s"
		   done (if (= done 1) "" "s")
		   (if accept "accepted" "rejected")))))))

(defun org-change-accept-by-author ()
  "Accept every change by one author, in the region or the whole buffer."
  (interactive)
  (org-change--by-author t))

(defun org-change-reject-by-author ()
  "Reject every change by one author, in the region or the whole buffer."
  (interactive)
  (org-change--by-author nil))

;;; Comments

(defun org-change-comment ()
  "Add or edit the comment on the change at point.
Prompt for the comment text, pre-filled with the existing one.  Any
author stamped on the change is kept; an empty comment removes it."
  (interactive)
  (let ((change (org-change--at-change)))
    (unless change
      (user-error "No change at point"))
    ;; Capture positions and the raw comment before prompting or calling
    ;; `org-change--split-comment', both of which clobber the match data.
    (let* ((beg (car change))
	   (end (cdr change))
	   (pair-end (+ (match-end 2) 2))	; just after {!new!}{!old!}
	   (split (org-change--split-comment
		   (org-change--decode (or (match-string 3) ""))))
	   (author (car split))
	   (new-note (string-trim (read-string "Comment: " (cdr split))))
	   (comment (org-change--join-comment author new-note))
	   (markup (if (equal comment "")
		       ""
		     (format "{!%s!}" (org-change--encode comment))))
	   ;; The old comment markup is read-only; rewrite it anyway.
	   (inhibit-read-only t))
      (delete-region pair-end end)
      (save-excursion
	(goto-char pair-end)
	(insert markup))
      (org-change-fontify beg (+ pair-end (length markup))))))

;;; Navigation between changes

(declare-function org-fold-folded-p "org-fold" (&optional pos spec-or-alias))
(declare-function org-fold-show-set-visibility "org-fold" (detail))
(declare-function org-fold-core-get-regions "org-fold-core"
		  (&rest keyword-args))

;; `org-fold-core-regions' is a macro, not a function, so it has to be
;; loaded when this file is compiled: without it the call below is
;; compiled as a function call and fails at run time with
;; `invalid-function'.  A `declare-function' would not do.  org-fold-core
;; ships with Emacs, and the mode only calls it inside `org-mode'.
(eval-when-compile (require 'org-fold-core))
;; Called by the code that macro expands to.
(declare-function org-fold-core-region "org-fold-core"
		  (from to flag &optional spec-or-alias))

(defvar-local org-change--fold-restore nil
  "Function that restores the fold state saved before the last jump.
Nil when there is nothing to restore.  See `org-change--reveal'.")

(defun org-change--restore-fold ()
  "Restore the fold state saved by the previous jump, if any."
  (when org-change--fold-restore
    (funcall org-change--fold-restore)
    (setq org-change--fold-restore nil)))

(defun org-change--reveal ()
  "Reveal point if org folding hides it, saving the prior fold state.
The saved state is restored on the next jump, so stepping to the
next or previous change re-folds whatever this jump opened.  Does
nothing outside `org-mode'."
  (when (and (derived-mode-p 'org-mode)
	     (fboundp 'org-fold-folded-p)
	     (org-fold-folded-p (point)))
    (let ((saved (org-fold-core-get-regions :with-markers t)))
      (setq org-change--fold-restore
	    (lambda ()
	      (org-fold-core-regions saved :override t :clean-markers t))))
    (org-fold-show-set-visibility 'canonical)))

(defun org-change--unfold-at-point ()
  "Reveal any org fold hiding point, so typing there is not blocked.
`org-change-replace' and `org-change-add' leave point on a space
placeholder for typing; when that lands in folded text, Org
refuses the edit (\"Edit in invisible region aborted\").  Revealing
the fold first avoids that.  Does nothing outside `org-mode'."
  (when (and (derived-mode-p 'org-mode)
	     (fboundp 'org-fold-folded-p)
	     (org-fold-folded-p (point)))
    (org-fold-show-set-visibility 'canonical)))

(defun org-change--goto-change (dest)
  "Move to DEST, restoring the previous reveal, revealing DEST, and
recentering the window as `recenter-top-bottom' (\\[recenter-top-bottom]) does."
  (org-change--restore-fold)
  (goto-char dest)
  (org-change--reveal)
  (when (get-buffer-window (current-buffer))
    ;; Center the change like C-l.  Bind `last-command' so that
    ;; pressing the jump key repeatedly keeps centering rather than
    ;; cycling `recenter-top-bottom' to the top and bottom.
    (let ((last-command nil))
      (recenter-top-bottom))))

(defun org-change-next-change ()
  "Move point to the beginning of the next change.
If point is inside a change, move to the one after it.  If there is
no later change, leave point where it is and say so.

When the target change is hidden by org folding, reveal it; the
previous reveal is restored, so each jump shows one change at a
time."
  (interactive)
  (let* ((origin (point))
	 (here (org-change--at-change))
	 ;; Start past the current change: searching from inside one, the
	 ;; parser could latch onto its second `{!' field and mis-span.
	 (start (if here (cdr here) origin))
	 (dest nil))
    (save-excursion
      (goto-char start)
      (when (org-change--search-forward nil t)
	(setq dest (match-beginning 0))))
    (if (and dest (> dest origin))
	(org-change--goto-change dest)
      (message "No next change"))))

(defun org-change-previous-change ()
  "Move point to the beginning of the previous change.
If point is inside a change, move to the one before it.  If there is
no earlier change, leave point where it is and say so.

When the target change is hidden by org folding, reveal it; the
previous reveal is restored, so each jump shows one change at a
time."
  (interactive)
  (let ((origin (point))
	(dest nil))
    (save-excursion
      (goto-char (point-min))
      (while (org-change--search-forward origin t)
	(when (< (match-beginning 0) origin)
	  (setq dest (match-beginning 0)))))
    (if dest
	(org-change--goto-change dest)
      (message "No previous change"))))

;;; Help

(defvar org-change--help-table
  '((org-change-add-key . "Mark the region as an addition (or start typing new text)")
    (org-change-delete-key . "Mark the region as a deletion")
    (org-change-replace-key . "Replace the region with new text")
    (org-change-kill-key . "Kill (cut) the region, or the change at point, to move")
    (org-change-yank-key . "Yank (paste) as an addition")
    (org-change-accept-key . "Accept the change at point (or in the region)")
    (org-change-reject-key . "Reject the change at point (or in the region)")
    (org-change-accept-and-next-key . "Accept the change, then go to the next one")
    (org-change-reject-and-next-key . "Reject the change, then go to the next one")
    (org-change-accept-reject-all-key . "Accept or reject every change, one by one")
    (org-change-comment-key . "Add or edit the change's comment")
    (org-change-annotate-key . "Highlight the region and comment on it")
    (org-change-next-key . "Go to the next change")
    (org-change-previous-key . "Go to the previous change")
    (org-change-overview-key . "List every change in a side window")
    (org-change-info-key . "Report the number of additions, deletions, replacements")
    (org-change-fontify-key . "Re-fontify the buffer")
    (org-change-abort-key . "Abort a change edit started from the overview")
    (org-change-help-key . "Show this help"))
  "Rows of (KEY-VARIABLE . DESCRIPTION) for `org-change-help'.")

(defun org-change--help-string ()
  "Return the current key bindings and their descriptions as text."
  (mapconcat
   (lambda (row)
     (format "  %-8s  %s"
	     (key-description (symbol-value (car row)))
	     (cdr row)))
   org-change--help-table "\n"))

(defun org-change-help ()
  "Display the Org Change key bindings, with a description of each."
  (interactive)
  (with-help-window "*Org Change Help*"
    (princ "Org Change key bindings:\n\n")
    (princ (org-change--help-string))
    (princ "\n")))

;;; Overview of the changes in a side window

(defvar org-change-overview-buffer-name "*Org Change Overview*"
  "Name of the buffer listing the changes of another buffer.")

(defvar-local org-change-overview--source nil
  "The buffer whose changes the overview lists.")

(defvar-local org-change-overview--filter nil
  "The author the overview is filtered to.
An id string shows only that author's changes; the symbol
`unattributed' shows only changes with no author; nil shows every
change.")

(defvar-local org-change-overview--tick nil
  "Value of `buffer-chars-modified-tick' in the source at the last render.
Read when the overview window is selected or left, so that a list
the text has outgrown is rebuilt rather than shown stale.")

(defun org-change--author-label (id)
  "Return a completion label for author ID: \"ID  (Name)\", or \"ID\".
The name comes from `org-change-authors'; an id that is not
registered there is shown on its own."
  (let ((name (plist-get (cdr (assoc id org-change-authors)) :name)))
    (if (and name (not (string-empty-p name)))
	(format "%s  (%s)" id name)
      id)))

(defun org-change--change-author ()
  "Return the author id of the change just matched, or nil.
The author is the @ID prefix of the comment group, read the way the
on-screen comment and the exporters read it.  Uses the match data of
`org-change--regexp', so it must be called right after a search; it
saves that data, so a caller walking the buffer can call it between
searches."
  (save-match-data
    (car (org-change--split-comment
	  (org-change--decode (or (match-string-no-properties 3) ""))))))

(defun org-change--authors-present ()
  "Return (IDS . UNATTRIBUTED) for the changes in the current buffer.
IDS is the distinct author ids that occur, in first-seen order.
UNATTRIBUTED is non-nil when at least one change has no author.  The
empty change is skipped, as it is everywhere else."
  (save-excursion
    (goto-char (point-min))
    (let ((ids nil) (unattr nil))
      (while (org-change--search-forward nil t)
	(let ((new (match-string-no-properties 1))
	      (old (match-string-no-properties 2))
	      (author (org-change--change-author)))
	  (unless (and (equal new "") (equal old ""))
	    (if author
		(unless (member author ids) (push author ids))
	      (setq unattr t)))))
      (cons (nreverse ids) unattr))))

(defun org-change--change-summary ()
  "Return a one-line description of the change just matched.
Uses the match data of `org-change--regexp', so it has to be called
right after a search.  A deletion has no new text to show, so its
old text is shown behind `org-change-deleted-marker' instead."
  (let* ((new (org-change--decode (match-string-no-properties 1)))
	 (old (org-change--decode (match-string-no-properties 2)))
	 (text (cond
		;; A deletion has no new text: always show what was removed.
		((equal new "") (concat org-change-deleted-marker old))
		;; An annotation is the same on both sides: show it once.
		((equal new old) new)
		;; A replacement shows its removed text only when
		;; `org-change-show-deleted' is on, as the buffer does.
		((and org-change-show-deleted (not (equal old "")))
		 (concat new org-change-deleted-marker old))
		(t new)))
	 (line (car (split-string text "\n"))))
    (if (string-empty-p (string-trim line))
	"(empty)"
      (string-trim line))))

(defun org-change--overview-entries (buffer)
  "Return one entry per change in BUFFER, in order.
An entry is a list (MARKER LINE SUMMARY): where the change starts,
the line it is on, and a one-line description of it."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (let ((entries nil))
	(while (org-change--search-forward nil t)
	  (let* ((beg (match-beginning 0))
		 ;; Author before summary: `--change-author' saves the match
		 ;; data, so `--change-summary' still sees this change.
		 (author (org-change--change-author))
		 (summary (org-change--change-summary)))
	    (push (list (copy-marker beg) (line-number-at-pos beg) summary author)
		  entries)))
	(nreverse entries)))))

(defun org-change-overview--filter-entries (entries)
  "Return the ENTRIES that match `org-change-overview--filter'.
Each entry is (MARKER LINE SUMMARY AUTHOR)."
  (let ((filter org-change-overview--filter))
    (cond
     ((null filter) entries)
     ((eq filter 'unattributed)
      (seq-filter (lambda (e) (null (nth 3 e))) entries))
     (t (seq-filter (lambda (e) (equal (nth 3 e) filter)) entries)))))

(defun org-change-overview--header ()
  "Return the header line naming the active author filter."
  (concat "Author: "
	  (cond ((null org-change-overview--filter) "all")
		((eq org-change-overview--filter 'unattributed) "(unattributed)")
		(t org-change-overview--filter))))

(defun org-change-overview--render ()
  "Fill the overview buffer from the changes of its source.
Point stays on the line it was on, so that accepting or rejecting
a change leaves the cursor on the one that takes its place.  The
window showing the overview is what point is read from and written
back to: refreshing from the other buffer must not lose the place
the cursor holds on screen."
  (let* ((source org-change-overview--source)
	 (entries (and (buffer-live-p source)
		       (org-change-overview--filter-entries
			(org-change--overview-entries source))))
	 (window (get-buffer-window (current-buffer) t))
	 (line (line-number-at-pos (if window (window-point window) (point))))
	 (inhibit-read-only t))
    (setq header-line-format (org-change-overview--header))
    (erase-buffer)
    (if (null entries)
	(insert "No changes")
      (let ((width (apply #'max 0
			  (mapcar (lambda (e) (length (or (nth 3 e) "")))
				  entries))))
	(dolist (entry entries)
	  (let ((start (point))
		(author (nth 3 entry)))
	    (insert (format "%4d  " (nth 1 entry)))
	    (when (> width 0)
	      (let ((astart (point)))
		(insert (format (format "%%-%ds  " width) (or author "")))
		(when author
		  (put-text-property astart (+ astart (length author))
				     'face (org-change--change-face author)))))
	    (insert (nth 2 entry) "\n")
	    (put-text-property start (point) 'org-change-marker (car entry))))))
    (goto-char (point-min))
    (forward-line (1- line))
    ;; The last line may have gone: do not sit past the end of the list.
    (when (and (eobp) (not (bobp)))
      (forward-line -1))
    (when window
      (set-window-point window (point)))
    (setq org-change-overview--tick
	  (and (buffer-live-p source) (buffer-chars-modified-tick source)))
    (set-buffer-modified-p nil)))

(defun org-change-overview--refresh-if-stale ()
  "Re-render the overview if its source has been edited since the last render.
Cheap enough to call on every window selection: the source's
modification tick is compared, and the list is rebuilt only when
the text has actually moved on."
  (let ((source org-change-overview--source))
    (when (and (buffer-live-p source)
	       (not (equal org-change-overview--tick
			   (buffer-chars-modified-tick source))))
      (org-change-overview--render))))

(defun org-change-overview--selection-change (window)
  "Keep the overview in step with its source, on entering or leaving WINDOW.
Run from `window-selection-change-functions', buffer-locally in
the overview, so it fires whenever that window is selected or
deselected.  Edits to the text -- a change added, a comment
written, a line moved -- do not refresh the list as they happen;
noticing them when the cursor crosses into or out of the window
means the list is current whenever it is being used."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (derived-mode-p 'org-change-overview-mode)
	(org-change-overview--refresh-if-stale)))))

(defun org-change--overview-update ()
  "Refresh the overview, if one is open on this buffer.
Accepting or rejecting in the text itself would otherwise leave the
list showing a change that is no longer there."
  (let ((buffer (get-buffer org-change-overview-buffer-name))
	(source (current-buffer)))
    (when (and buffer (not (eq buffer source)))
      (with-current-buffer buffer
	(when (eq org-change-overview--source source)
	  (org-change-overview--render))))))

(defun org-change-overview--marker ()
  "Return the marker of the change listed on this line."
  (or (get-text-property (line-beginning-position) 'org-change-marker)
      (user-error "No change on this line")))

(defun org-change-overview--source-window ()
  "Return a window showing the source buffer, displaying it if need be."
  (let ((source org-change-overview--source))
    (unless (buffer-live-p source)
      (user-error "The buffer this overview describes is gone"))
    (or (get-buffer-window source)
	(display-buffer source '(nil (inhibit-same-window . t))))))

(defun org-change-overview-filter ()
  "Show only the changes of one author, or of none, or all again.
Prompts for an author present in the buffer, with a (unattributed)
choice when there are un-tagged changes and an All choice to clear
the filter."
  (interactive)
  (unless (buffer-live-p org-change-overview--source)
    (user-error "The buffer this overview describes is gone"))
  (let* ((present (with-current-buffer org-change-overview--source
		    (org-change--authors-present)))
	 (alist (append
		 (mapcar (lambda (id)
			   (cons (org-change--author-label id) id))
			 (car present))
		 (when (cdr present) '(("(unattributed)" . unattributed)))
		 '(("All" . nil))))
	 (choice (completing-read "Show author: " (mapcar #'car alist) nil t)))
    (setq org-change-overview--filter (cdr (assoc choice alist)))
    (org-change-overview--render)))

(defun org-change-overview-goto ()
  "Go to the change listed on this line, in the buffer it belongs to."
  (interactive)
  (let ((marker (org-change-overview--marker))
	(window (org-change-overview--source-window)))
    (select-window window)
    (org-change--goto-change (marker-position marker))))

(defun org-change-overview--show-in-source ()
  "Move point to this line's change in the source, keeping the overview selected.
When the source is shown in a window, reveal and recenter the
change there as `org-change--goto-change' does; otherwise just
move point in the source buffer.  Does nothing when the line
lists no change."
  (let ((marker (get-text-property (line-beginning-position) 'org-change-marker))
	(source org-change-overview--source))
    (when (and marker (buffer-live-p source) (marker-buffer marker))
      (let ((window (get-buffer-window source t)))
	(if (window-live-p window)
	    (with-selected-window window
	      (org-change--goto-change (marker-position marker)))
	  (with-current-buffer source
	    (goto-char (marker-position marker))
	    (org-change--reveal)))))))

(defun org-change-overview--follow ()
  "Show the current line's change in the source, from `post-command-hook'.
Moving through the overview then moves point to the matching
change without leaving the overview window."
  (when (derived-mode-p 'org-change-overview-mode)
    (org-change-overview--show-in-source)))

(defun org-change-overview--entry-line-p ()
  "Non-nil when the line at point lists a change."
  (get-text-property (line-beginning-position) 'org-change-marker))

(defun org-change-overview-next ()
  "Move to the next change listed in the overview.
The source buffer follows, as it does for the arrow keys.  Point
stays put when this line is the last."
  (interactive)
  (let ((origin (point)))
    (forward-line 1)
    (unless (org-change-overview--entry-line-p)
      (goto-char origin)
      (message "No next change"))))

(defun org-change-overview-previous ()
  "Move to the previous change listed in the overview.
The source buffer follows, as it does for the arrow keys.  Point
stays put when this line is the first."
  (interactive)
  (if (= (line-beginning-position) (point-min))
      (message "No previous change")
    (forward-line -1)))

(defun org-change-overview--apply (accept)
  "Accept or reject the change listed on this line, in its own buffer.
ACCEPT is as in `org-change--apply-change'.  The overview is
refreshed, and the cursor stays put, so it ends up on the change
that moves into the place of the one just dealt with."
  (let ((marker (org-change-overview--marker))
	(source org-change-overview--source))
    (unless (buffer-live-p source)
      (user-error "The buffer this overview describes is gone"))
    (with-current-buffer source
      (save-excursion
	(goto-char marker)
	(org-change--apply-change accept)))
    (org-change-overview--render)
    ;; Move the source view onto the change that takes this one's place.
    (org-change-overview--show-in-source)
    (message "Change %s" (if accept "accepted" "rejected"))))

(defun org-change-overview-accept ()
  "Accept the change listed on this line, in the buffer it belongs to."
  (interactive)
  (org-change-overview--apply t))

(defun org-change-overview-reject ()
  "Reject the change listed on this line, in the buffer it belongs to."
  (interactive)
  (org-change-overview--apply nil))

;;; Editing a change from the overview

(defvar-local org-change--edit-session nil
  "State for a change being edited from the overview, or nil.
A plist with :overview (the overview buffer to return to),
:marker (a marker kept on the change's start) and :snapshot (the
change's original markup, restored by `org-change-abort-edit').")

(defun org-change--end-edit-session ()
  "Tear down any edit-session state in the current buffer."
  (when org-change--edit-session
    (let ((marker (plist-get org-change--edit-session :marker)))
      (when (markerp marker) (set-marker marker nil)))
    (setq org-change--edit-session nil))
  (remove-hook 'post-command-hook #'org-change--edit-watch t))

(defun org-change--finish-edit ()
  "Clear the edit session and return to its overview window."
  (let ((overview (plist-get org-change--edit-session :overview)))
    (org-change--end-edit-session)
    (when (buffer-live-p overview)
      (let ((window (get-buffer-window overview)))
	(when (window-live-p window) (select-window window)))
      (with-current-buffer overview (org-change-overview--render)))))

(defun org-change--edit-watch ()
  "Return to the overview once the edited change has been resolved.
Runs from `post-command-hook' in the source buffer: when the
change no longer begins at its marker -- because it was accepted
or rejected -- the edit is finished."
  (let* ((session org-change--edit-session)
	 (marker (and session (plist-get session :marker))))
    (when (and (markerp marker) (marker-buffer marker))
      (unless (save-excursion
		(goto-char (marker-position marker))
		(looking-at-p org-change--regexp))
	(org-change--finish-edit)))))

(defun org-change-overview-edit ()
  "Edit the change on this line in the buffer being reviewed.
Focus moves to the change in the source window, point in its new
text.  Accepting or rejecting it there returns here;
\\<org-change-mode-map>\\[org-change-abort-edit] aborts, restoring
the change, and returns here."
  (interactive)
  (let ((marker (org-change-overview--marker))
	(source org-change-overview--source)
	(overview (current-buffer))
	(window (org-change-overview--source-window)))
    (select-window window)
    (org-change--goto-change (marker-position marker))
    (with-current-buffer source
      (org-change--end-edit-session)
      (let ((change (save-excursion
		      (goto-char (marker-position marker))
		      (org-change--at-change))))
	(when change
	  (setq org-change--edit-session
		(list :overview overview
		      :marker (copy-marker (car change) t)
		      :snapshot (buffer-substring-no-properties
				 (car change) (cdr change))))
	  (add-hook 'post-command-hook #'org-change--edit-watch nil t)
	  ;; Put point in the new text, ready to type.
	  (goto-char (min (+ (car change) 2) (cdr change))))))))

(defun org-change-abort-edit ()
  "Abort a change edit begun from the overview.
Restore the change to its state when the edit began, and return to
the overview.  Does nothing when no such edit is in progress.
See `org-change-overview-edit'."
  (interactive)
  (let ((session org-change--edit-session))
    (if (not session)
	(message "No change edit to abort")
      (let* ((marker (plist-get session :marker))
	     (snapshot (plist-get session :snapshot))
	     (beg (marker-position marker)))
	(save-excursion
	  (goto-char beg)
	  (let ((change (org-change--at-change))
		(inhibit-read-only t))
	    (when change
	      (org-change--unprotect (car change) (cdr change))
	      (delete-region (car change) (cdr change)))
	    (goto-char beg)
	    (insert snapshot)
	    (org-change-fontify beg (+ beg (length snapshot)))))
	(org-change--finish-edit)))))

(defun org-change--bare-key (key)
  "Return the last event of KEY on its own, as a key sequence.
The overview needs no prefix -- there is nothing to type there --
so `C-` k\=' also answers to plain `k\='.  Taking the last event
rather than a fixed letter keeps that true when the bindings are
customized."
  (let ((events (listify-key-sequence key)))
    (and events (vector (car (last events))))))

(defvar org-change-overview-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'org-change-overview-goto)
    (define-key map "n" #'org-change-overview-next)
    (define-key map "p" #'org-change-overview-previous)
    (define-key map "e" #'org-change-overview-edit)
    (define-key map "a" #'org-change-overview-filter)
    (dolist (row `((,org-change-accept-key . org-change-overview-accept)
		   (,org-change-reject-key . org-change-overview-reject)))
      (define-key map (car row) (cdr row))
      (let ((bare (org-change--bare-key (car row))))
	(when bare
	  (define-key map bare (cdr row)))))
    map)
  "Keymap of `org-change-overview-mode'.
Inherits `special-mode-map', which is where `q\=' and the usual
scrolling keys come from.  The accept and reject keys are bound
both as they are in the text and without their prefix.")

(define-derived-mode org-change-overview-mode special-mode "Org Change"
  "Major mode for the buffer listing the changes of another buffer.

Move with \\[org-change-overview-next] and \\[org-change-overview-previous], or with the arrow keys: the source
buffer follows, showing the change on the current line.  The list
is rebuilt whenever you enter or leave the window and the text has
been edited meanwhile, so it keeps up with the buffer without a
manual refresh.  Press \\[org-change-overview-goto] to
jump into the source at that change, \\[org-change-overview-edit]
to edit it there (accepting or rejecting returns here, and
\\<org-change-mode-map>\\[org-change-abort-edit]\
\\<org-change-overview-mode-map> aborts and restores it),
\\[org-change-overview-filter] to show only one author's changes,
\\[revert-buffer] to refresh the list, and \\[quit-window] to close
the window.  The accept and reject keys act on the change listed on
this line, in the buffer being reviewed, and then move on to the
next; there is nothing to type here, so they work without their
prefix as well."
  (setq truncate-lines t)
  (setq-local revert-buffer-function
	      (lambda (&rest _) (org-change-overview--render)))
  (add-hook 'post-command-hook #'org-change-overview--follow nil t)
  (add-hook 'window-selection-change-functions
	    #'org-change-overview--selection-change nil t))

(defun org-change-overview ()
  "List every change of this buffer, one line each, in a side window.
The window is selected, so you can move through the changes right
away.  See `org-change-overview-mode' for what the keys do."
  (interactive)
  (let ((source (current-buffer))
	(buffer (get-buffer-create org-change-overview-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'org-change-overview-mode)
	(org-change-overview-mode))
      ;; After the mode: turning it on kills the buffer-local variables.
      (setq org-change-overview--source source)
      (setq org-change-overview--filter nil)
      (org-change-overview--render))
    (select-window
     (display-buffer buffer
		     `((display-buffer-in-side-window)
		       (side . ,org-change-overview-side)
		       (window-width . ,org-change-overview-width))))))

;;; Counting changes

(defun org-change--counts ()
  "Return the list (ADDITIONS DELETIONS REPLACEMENTS ANNOTATIONS).
The empty change `{!!}{!!}' is not counted.  An annotation has the
same text on both sides."
  (let ((add 0) (del 0) (rep 0) (ann 0))
    (save-excursion
      (goto-char (point-min))
      (while (org-change--search-forward nil t)
	(let ((new (match-string 1))
	      (old (match-string 2)))
	  (cond
	   ((and (equal new "") (equal old "")))	; empty change: skip
	   ((equal old "") (setq add (1+ add)))		; addition
	   ((equal new "") (setq del (1+ del)))		; deletion
	   ((equal new old) (setq ann (1+ ann)))	; annotation
	   (t (setq rep (1+ rep)))))))			; replacement
    (list add del rep ann)))

(defun org-change-info ()
  "Show the number of additions, deletions, replacements, and annotations."
  (interactive)
  (pcase-let ((`(,add ,del ,rep ,ann) (org-change--counts)))
    (if (zerop (+ add del rep ann))
	(message "No changes")
      (message "%d addition%s, %d deletion%s, %d replacement%s, %d annotation%s"
	       add (if (= add 1) "" "s")
	       del (if (= del 1) "" "s")
	       rep (if (= rep 1) "" "s")
	       ann (if (= ann 1) "" "s")))))

(defun org-change-toggle-deleted-text ()
  "Show/hide deleted text, in the buffer and in any open overview."
  (interactive)
  (setq org-change-show-deleted (not org-change-show-deleted))
  (org-change-fontify)
  (org-change--overview-update))

;;; Generating changes from two versions

(defun org-change--tokenize (string)
  "Split STRING into a list of word and non-word runs.
Concatenating the result reproduces STRING.  Splitting on word
boundaries makes the diff align on words, so changes read
naturally rather than character by character."
  (let ((tokens nil)
	(start 0)
	(len (length string)))
    (while (< start len)
      (string-match "[[:word:]]+\\|[^[:word:]]+" string start)
      (push (substring string start (match-end 0)) tokens)
      (setq start (match-end 0)))
    (nreverse tokens)))

(defun org-change--diff-ops (old new)
  "Return diff operations turning token list OLD into token list NEW.
Each operation is a cons: (equal . TOKEN), (old . TOKEN) for a
token only in OLD, or (new . TOKEN) for a token only in NEW.  Uses
a longest-common-subsequence table, so the shared text is kept and
only the differences are marked."
  (let* ((a (vconcat old))
	 (b (vconcat new))
	 (n (length a))
	 (m (length b))
	 (w (1+ m))
	 (dp (make-vector (* (1+ n) w) 0))
	 (i (1- n)))
    ;; Fill the LCS-length table from the bottom-right corner.
    (while (>= i 0)
      (let ((j (1- m)))
	(while (>= j 0)
	  (aset dp (+ (* i w) j)
		(if (equal (aref a i) (aref b j))
		    (1+ (aref dp (+ (* (1+ i) w) (1+ j))))
		  (max (aref dp (+ (* (1+ i) w) j))
		       (aref dp (+ (* i w) (1+ j))))))
	  (setq j (1- j))))
      (setq i (1- i)))
    ;; Walk the table from the top-left to recover the operations.
    (let ((ops nil) (i 0) (j 0))
      (while (and (< i n) (< j m))
	(cond
	 ((equal (aref a i) (aref b j))
	  (push (cons 'equal (aref a i)) ops)
	  (setq i (1+ i) j (1+ j)))
	 ((>= (aref dp (+ (* (1+ i) w) j)) (aref dp (+ (* i w) (1+ j))))
	  (push (cons 'old (aref a i)) ops)
	  (setq i (1+ i)))
	 (t
	  (push (cons 'new (aref b j)) ops)
	  (setq j (1+ j)))))
      (while (< i n) (push (cons 'old (aref a i)) ops) (setq i (1+ i)))
      (while (< j m) (push (cons 'new (aref b j)) ops) (setq j (1+ j)))
      (nreverse ops))))

(defun org-change--change-markup (new old)
  "Return change markup for NEW replacing OLD.
Either string may be empty, giving an addition or a deletion; both
empty gives the empty string.  Content is escaped so delimiters in
the diffed text are safe."
  (cond
   ((and (equal old "") (equal new "")) "")
   ((equal old "") (format "{!%s!}{!!}" (org-change--encode new)))
   ((equal new "") (format "{!!}{!%s!}" (org-change--encode old)))
   (t (format "{!%s!}{!%s!}"
	      (org-change--encode new)
	      (org-change--encode old)))))

(defun org-change--diff-to-markup (old new)
  "Return the string NEW annotated with change markup relative to OLD.
OLD and NEW are strings.  Text only in NEW becomes an addition,
text only in OLD a deletion, and a changed span a replacement;
shared text is left verbatim.  Adjacent differing tokens are
coalesced into a single change.  The result round-trips: accepting
every change yields NEW, rejecting every change yields OLD."
  (let ((ops (org-change--diff-ops (org-change--tokenize old)
				   (org-change--tokenize new)))
	(pieces nil)
	(old-run "")
	(new-run ""))
    (dolist (op ops)
      (pcase (car op)
	('equal
	 (push (org-change--change-markup new-run old-run) pieces)
	 (setq old-run "" new-run "")
	 (push (cdr op) pieces))
	('old (setq old-run (concat old-run (cdr op))))
	('new (setq new-run (concat new-run (cdr op))))))
    (push (org-change--change-markup new-run old-run) pieces)
    (apply #'concat (nreverse pieces))))

(defun org-change--file-string (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun org-change--git-string (rev)
  "Return the current buffer's file contents at git revision REV.
Signal a `user-error' if git, the file, or the revision is not
available, so the buffer is left untouched."
  (unless (executable-find "git")
    (user-error "Git is not available; compare against a file instead"))
  (let ((file (buffer-file-name)))
    (unless file
      (user-error "Buffer is not visiting a file; compare against a file instead"))
    (let* ((default-directory (file-name-directory file))
	   (root (ignore-errors
		   (with-temp-buffer
		     (when (zerop (call-process "git" nil t nil
						"rev-parse" "--show-toplevel"))
		       (string-trim (buffer-string)))))))
      (unless root
	(user-error "%s is not in a git repository" file))
      (let ((rel (file-relative-name file root)))
	(with-temp-buffer
	  (unless (zerop (call-process "git" nil t nil
				       "show" (format "%s:%s" rev rel)))
	    (user-error "Cannot read %s at git revision %s" rel rev))
	  (buffer-string))))))

(defun org-change-from-diff (source)
  "Rewrite the current buffer to review the changes SOURCE brings in.
The current buffer is the base version; SOURCE provides the new
version, as a cons cell, either (file . FILENAME) or (git . REVISION).
The differences are shown as tracked changes over the buffer, so
accepting them adopts SOURCE's text and rejecting them keeps the
buffer as it was.

Interactively, prompt for a file holding the new version; with a
prefix argument, prompt instead for a git revision (default HEAD)
and use the buffer's own file as it was at that revision.  Git mode
signals an error, leaving the buffer untouched, when git or the
file is not available.

The buffer is replaced in a single undoable step, so `undo'
restores it as well."
  (interactive
   (list (if current-prefix-arg
	     (cons 'git (read-string "New version -- git revision: " "HEAD"))
	   (cons 'file (read-file-name "New version file: " nil nil t)))))
  (let* ((base (buffer-substring-no-properties (point-min) (point-max)))
	 (incoming (pcase source
		     (`(file . ,f) (org-change--file-string f))
		     (`(git . ,rev) (org-change--git-string rev))
		     (_ (user-error "Invalid diff source: %S" source))))
	 (markup (org-change--diff-to-markup base incoming))
	 ;; The buffer may already carry read-only change markup.
	 (inhibit-read-only t))
    (atomic-change-group
      (delete-region (point-min) (point-max))
      (insert markup)
      (goto-char (point-min)))
    (unless org-change-mode (org-change-mode 1))
    (org-change-fontify)
    (message "Showing changes from %s -- accept to adopt them, reject to keep yours"
	     (pcase source (`(file . ,f) f) (`(git . ,rev) rev)))))

;;; Converting from old link syntax

(defun org-change-convert-from-links ()
  "Convert old change link syntax to new markup syntax in the buffer.
The old syntax is [[change:old text][new text]], used in versions
before 0.5.  This function converts all occurrences in the buffer
to the new {!new text!}{!old text!} syntax.

This requires `org-mode' to be available for `org-link-unescape'."
  (interactive)
  (require 'ol)
  (let ((old-regexp "\\[\\[change:\\(.*?\\)\\]\\[\\(.*?\\)\\]\\]")
	(count 0))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward old-regexp nil t)
	(let* ((old-text (org-link-unescape (match-string 1)))
	       (raw-new (org-link-unescape (match-string 2)))
	       (mbeg (match-beginning 0))
	       (mend (match-end 0))
	       ;; Extract comment from **comment** at end of new text
	       (has-comment (string-match "\\(.*\\)\\*\\*\\(.+\\)\\*\\*$" raw-new))
	       (new-text (if has-comment (match-string 1 raw-new) raw-new))
	       (comment (if has-comment (match-string 2 raw-new) nil))
	       ;; Deletion: new text is the deleted marker
	       (new-text (if (equal new-text org-change-deleted-marker) "" new-text))
	       (replacement
		(concat (format "{!%s!}{!%s!}"
				(org-change--encode new-text)
				(org-change--encode old-text))
			(if comment
			    (format "{!%s!}" (org-change--encode comment))
			  ""))))
	  (delete-region mbeg mend)
	  (goto-char mbeg)
	  (insert replacement)
	  (setq count (1+ count)))))
    (when (> count 0)
      (org-change-fontify))
    (message "Converted %d change link%s" count (if (= count 1) "" "s"))))

;;; Export mechanism (requires org-mode)

(declare-function org-link-unescape "ol")
(declare-function org-export-derived-backend-p "ox")
(defvar org-export-before-processing-functions)
(defvar org-export-filter-final-output-functions)

(defun org-change--latex-options (author note)
  "Return the LaTeX optional-argument string for AUTHOR and NOTE.
AUTHOR becomes the changes package `id', NOTE its `comment'.  Either
may be empty; the result is empty when both are."
  (let ((parts nil))
    (when (and author (not (equal author "")))
      (push (format "id=%s" author) parts))
    (when (and note (not (equal note "")))
      (push (format "comment=%s" note) parts))
    (if parts
	(format "[%s]" (mapconcat #'identity (nreverse parts) ", "))
      "")))

(defun org-change--export-latex (old-text new-text comment)
  "Export a change to LaTeX.
OLD-TEXT, NEW-TEXT, and COMMENT are the elements of the change; an
@ID prefix in COMMENT is exported as the changes package author id.
Only the command syntax is wrapped in @@latex:...@@ export snippets;
the content between them is left as bare org, so org exports it."
  (let* ((split (org-change--split-comment comment))
	 (opts (org-change--latex-options (car split) (cdr split))))
    ;; The change content is left as bare org, wrapped only by
    ;; `@@latex:...@@' export snippets around the command syntax, so
    ;; org exports it -- emphasis, links, citations, math, and character
    ;; escaping all apply -- while raw LaTeX passes through as fragments.
    (cond ((equal old-text "")
	   (format "@@latex:\\added%s{@@%s@@latex:}@@" opts new-text))
	  ((equal new-text "")
	   (format "@@latex:\\deleted%s{@@%s@@latex:}@@" opts old-text))
	  ((equal new-text old-text)
	   (format "@@latex:\\highlight%s{@@%s@@latex:}@@" opts new-text))
	  (t
	   (format "@@latex:\\replaced%s{@@%s@@latex:}{@@%s@@latex:}@@"
		   opts new-text old-text)))))

(defun org-change--latex-author-defs ()
  "Return \\definechangesauthor lines for every author in `org-change-authors'."
  (mapconcat
   (lambda (entry)
     (let ((id (car entry))
	   (props (cdr entry)))
       (format "\\definechangesauthor[name={%s}, color={%s}]{%s}\n"
	       (or (plist-get props :name) id)
	       (or (plist-get props :color) "black")
	       id)))
   org-change-authors ""))

(defun org-change--make-span (class text)
  "Return string <span class=\"CLASS\">TEXT</span> for HTML export."
    (if (equal text "")
	""
      (format "<span class=\"%s\">%s</span>" class text)))

(defun org-change--html-class (base author)
  "Return the span class BASE, with the AUTHOR class appended if any."
  (if (and author (not (equal author "")))
      (format "%s org-change-author-%s" base author)
    base))

(defun org-change--export-html (old-text new-text comment)
  "Export a change to HTML.
OLD-TEXT, NEW-TEXT, and COMMENT are the elements of the change; an
@ID prefix in COMMENT tags the spans with an org-change-author-ID
class.  Only the span tags are wrapped in @@html:...@@ export
snippets; the content between them is left as bare org, so org
exports it."
  (let* ((split (org-change--split-comment comment))
	 (author (car split))
	 (note (cdr split))
	 (added (org-change--html-class "org-change-added" author))
	 (deleted (org-change--html-class "org-change-deleted" author))
	 (highlight (org-change--html-class "org-change-highlight" author))
	 (cspan (org-change--make-span "org-change-comment" note)))
    (cond ((equal old-text "")
	   (format "@@html:<span class=\"%s\">@@%s@@html:%s</span>@@"
		   added new-text cspan))
	  ((equal new-text "")
	   (format "@@html:<span class=\"%s\">@@%s@@html:%s</span>@@"
		   deleted old-text cspan))
	  ((equal new-text old-text)
	   (format "@@html:<span class=\"%s\">@@%s@@html:%s</span>@@"
		   highlight new-text cspan))
	  (t
	   (format
	    "@@html:<span class=\"%s\">@@%s@@html:%s</span><span class=\"%s\">@@%s@@html:</span>@@"
	    added new-text cspan deleted old-text)))))

(defun org-change--export-ascii (old-text new-text comment)
  "Export a change to plain text, as CriticMarkup.
OLD-TEXT, NEW-TEXT, and COMMENT are the elements of the change: an
addition becomes `{++new++}\=', a deletion `{--old--}\=', a
replacement `{~~old~>new~~}\=', and an annotation (both sides alike)
a highlight `{==text==}\='.  A comment follows as `{>>note<<}\=',
carrying the author of an @ID prefix as `{>>ID: note<<}\=', which is
how Emacs shows it.  Only the CriticMarkup punctuation is wrapped in
@@ascii:...@@ export snippets; the content between them is left as
bare org, so org exports it."
  (let* ((split (org-change--split-comment comment))
	 (author (car split))
	 (note (cdr split))
	 ;; The comment goes in the final closing snippet, so no two
	 ;; snippets sit adjacent.
	 (cm (if (equal note "")
		 ""
	       (format "{>>%s%s<<}"
		       (if (or (null author) (equal author ""))
			   ""
			 (concat author ": "))
		       note))))
    (cond ((equal old-text "")
	   (format "@@ascii:{++@@%s@@ascii:++}%s@@" new-text cm))
	  ((equal new-text "")
	   (format "@@ascii:{--@@%s@@ascii:--}%s@@" old-text cm))
	  ((equal new-text old-text)
	   (format "@@ascii:{==@@%s@@ascii:==}%s@@" new-text cm))
	  (t
	   (format "@@ascii:{~~@@%s@@ascii:~>@@%s@@ascii:~~}%s@@"
		   old-text new-text cm)))))

(defvar org-change--exporters
  '((latex . org-change--export-latex)
    (html . org-change--export-html)
    (ascii . org-change--export-ascii))
  "List of exporters known to Org Change.")

(defun org-change-add-export-backend (backend exporter)
  "Add export backend to Org Change.
The EXPORTER function must take arguments old-text, new-text, and
comment, and return a string appropriate to BACKEND."
  (add-to-list 'org-change--exporters (cons backend exporter)))

(defvar org-change-final
  nil
  "If nil, include changes when exporting, otherwise include only new text.")

(defun org-change--before-processing (backend)
  "Replace change markup in buffer before org parses it for BACKEND.
This runs on a temporary copy of the buffer via
`org-export-before-processing-functions', so modifications are
safe and do not affect the original buffer.  The copy carries the
read-only markup properties, so editing is enabled here."
  (goto-char (point-min))
  (let ((inhibit-read-only t))
   (while (org-change--search-forward nil t)
    (let* ((new-text (org-change--decode (match-string 1)))
	   (old-text (org-change--decode (match-string 2)))
	   (comment (org-change--decode (or (match-string 3) "")))
	   ;; The exporter may call `string-match' (for example to parse
	   ;; the author out of the comment), which would clobber the
	   ;; buffer match data that `replace-match' below relies on.
	   (replacement
	    (save-match-data
	      (cond
	       ;; An empty change has nothing to export
	       ((and (equal new-text "") (equal old-text "") (equal comment ""))
		"")
	       (org-change-final
		(if (equal new-text "") "" new-text))
	       (t
		(let ((exporter (alist-get
				 backend
				 org-change--exporters
				 nil nil
				 #'org-export-derived-backend-p)))
		  (if exporter
		      (funcall exporter old-text new-text comment)
		    (user-error "Change markup not supported in %s export"
				backend))))))))
      (replace-match replacement t t)))))

(defun org-change-filter-final-output (text backend _)
  "Add the changes.sty package and author definitions to the preamble.
TEXT is the whole document and BACKEND is checked for being
\\='latex or derived from \\='latex.  A `\\definechangesauthor' line
is emitted for each entry in `org-change-authors'."
  (if (and (org-export-derived-backend-p backend 'latex)
	   (not org-change-final))
      ;; Use a function replacement so backslashes in the injected
      ;; preamble are inserted verbatim, without `\N' processing.
      (replace-regexp-in-string
       "\\\\begin{document}"
       (lambda (_)
	 (concat
	  "\\usepackage"
	  (when (boundp 'org-change-latex-options) org-change-latex-options)
	  "{changes}\n"
	  (org-change--latex-author-defs)
	  "\\begin{document}"))
       text nil t)
    text))

(defun org-change--register-export-hooks ()
  "Register org export hooks for change markup processing."
  (add-to-list 'org-export-before-processing-functions
	       #'org-change--before-processing)
  (add-to-list 'org-export-filter-final-output-functions
	       #'org-change-filter-final-output))

(defun org-change--setup-export ()
  "Set up export hooks, deferring if ox is not yet loaded."
  (if (featurep 'ox)
      (org-change--register-export-hooks)
    (with-eval-after-load 'ox
      (org-change--register-export-hooks))))

;;; Minor mode definition

(define-minor-mode org-change-mode
  "Minor mode for annotating changes in text files."
  :lighter " Chg"
  :group 'org-change
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map org-change-add-key #'org-change-add)
            (define-key map org-change-delete-key #'org-change-delete)
            (define-key map org-change-kill-key #'org-change-kill)
            (define-key map org-change-yank-key #'org-change-yank)
            (define-key map org-change-replace-key #'org-change-replace)
            (define-key map org-change-accept-key #'org-change-accept)
            (define-key map org-change-reject-key #'org-change-reject)
            (define-key map org-change-accept-and-next-key #'org-change-accept-and-next)
            (define-key map org-change-reject-and-next-key #'org-change-reject-and-next)
            (define-key map org-change-accept-reject-all-key #'org-change-accept-reject-all)
            (define-key map org-change-fontify-key #'org-change-fontify)
            (define-key map org-change-comment-key #'org-change-comment)
            (define-key map org-change-annotate-key #'org-change-annotate)
            (define-key map org-change-next-key #'org-change-next-change)
            (define-key map org-change-previous-key #'org-change-previous-change)
            (define-key map org-change-overview-key #'org-change-overview)
            (define-key map org-change-info-key #'org-change-info)
            (define-key map org-change-help-key #'org-change-help)
            (define-key map org-change-abort-key #'org-change-abort-edit)
            map)
  (if org-change-mode
      (progn
	(add-hook 'post-self-insert-hook #'org-change--erase-extra-space 0 t)
	(add-hook 'after-change-functions #'org-change--after-change nil t)
	(add-hook 'post-command-hook #'org-change--cleanup-empty nil t)
	;; After cleanup, so it reads the point cleanup leaves behind.
	(add-hook 'post-command-hook #'org-change--keep-point t t)
	(org-change--setup-export)
	(setq-local org-change--extra-space-pos nil)
	(org-change-fontify))
    (remove-hook 'post-self-insert-hook #'org-change--erase-extra-space t)
    (remove-hook 'after-change-functions #'org-change--after-change t)
    (remove-hook 'post-command-hook #'org-change--cleanup-empty t)
    (remove-hook 'post-command-hook #'org-change--keep-point t)
    (org-change--forget-extra-space)
    (org-change--end-edit-session)
    (setq org-change--fold-restore nil)
    (org-change--remove-overlays)
    (org-change--unprotect (point-min) (point-max))))

(provide 'org-change)

;;; org-change.el ends here
