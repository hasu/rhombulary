;;; rhombulary-company.el --- Company completion support for Rhombulary  -*- lexical-binding: t; -*-

;; Author: Tero Hasu <tero@hasu.is>
;; Package-Requires: (company rhombulary)
;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; This package defines a `rhombulary-company' Company backend for Racket
;; name completion based on Rhombulary managed name tables.
;;
;; A `rhombulary-company-at-exp' variant of the backend is also included
;; to support the Scribble "@" syntax.
;;
;; A `rhombulary-company-dotted' variant of the backend is also
;; included to support qualified ("." separated) names, as are common
;; in Rhombus.
;;
;; A `rhombulary-company-all' variant of the `rhombulary-company'
;; backend is also included to support completion of definitions of
;; the same name, which can be useful for looking up the different
;; help strings, even though the actual completion is the same.
;;
;; All the backends check the `rhombulary-company-delete-suffix-only'
;; option to otherwise ignore but delete any suffix. This behavior is
;; intended to make it convenient to switch between different names of
;; the same prefix. As an example one might replace
;; "call-with-|current-continuation" with
;; "call-with-|escape-continuation", with "current-continuation" being
;; the suffix (following the cursor position). The backends do have
;; differences with respect to what they include in the prefix and the
;; suffix.
;;
;; All four backends implement the `quickhelp-string' command in
;; order to provide hover help via `company-quickhelp-local-mode', if
;; enabled.
;;
;; The `doc-buffer' command is also supported, to allow the same help
;; text to be displayed in a separate buffer instead.
;;
;; That blue boxes text does not tend to be suitably short for inline
;; display, but the `meta' command is nonetheless supported to the
;; extent that the backend logic can guess how to extract something
;; shorter from the text.
;;
;; The `kind' command is supported, but only to the extent that the
;; `rhombulary-company-kind-mapping' allows a kind to be determined
;; based on scribble/manual decorative labels (see defthing and
;; #:kind). Consequently if `rhombulary-company-kind-mapping' and
;; `rhombulary-company-default-kind' are both set to nil then the
;; feature is effectively disabled.
;;
;; The `rhombulary-company-all' backend additionally supports the
;; `annotation' command for disambiguation of completions of the same
;; name.

;;; Code:

(require 'company)
(require 'rhombulary) ;; for `rhombulary-value'
(require 'rhombulary-capf)

(defcustom rhombulary-company-delete-suffix-only nil
  "Whether to ignore suffix for filtering, but delete it.
In this case the symbol suffix at point when starting completion is not
used for filtering candidates, but it is unconditionally deleted on
completion."
  :type 'boolean
  :safe #'booleanp
  :group 'rhombulary)

(defun rhombulary-company-grab-symbol ()
  "Like `company-grab-symbol-parts', but simpler.
Grab even if the point is in the middle of a symbol, and return (PREFIX
SUFFIX), either of which may be the empty string. Note that the
definition of what is considered a symbol depends on the syntax class
definitions in effect."
  (let* ((middle (point))
         (end (save-excursion
                (skip-syntax-forward "w_")
                (point)))
         (begin (save-excursion
                  (skip-syntax-backward "w_")
                  (point)))
         (prefix (buffer-substring begin middle))
         (suffix (buffer-substring middle end)))
    (list prefix suffix)))

(defvar-local rhombulary-sub--suffix nil)

(defun rhombulary-sub--record-suffix (tuple)
  "Maybe drop and record suffix from (PREFIX SUFFIX) TUPLE."
  (if (and tuple rhombulary-company-delete-suffix-only)
      (prog1 (list (car tuple) "")
        (setq rhombulary-sub--suffix (cadr tuple)))
    tuple))

(defun rhombulary-delete-suffix ()
  "Delete any stored suffix at point."
  (when (and rhombulary-sub--suffix
             (looking-at-p (regexp-quote rhombulary-sub--suffix)))
    (let* ((beg (point))
           (end (+ beg (length rhombulary-sub--suffix))))
      (delete-region beg end))))

;;;###autoload
(defun rhombulary-company (command &optional arg &rest rest)
  "Rhombulary backend for Company.
COMMAND and ARG are as documented for Company backends, as are the REST
of the arguments."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'rhombulary-company))
    ('init
     ;; This calls `rhombulary-load' if necessary, and raises an error
     ;; if that fails, which will lead to the backend being disabled.
     (rhombulary-value 'bluebox-lookup-table t))
    ('prefix
     (rhombulary-sub--record-suffix (rhombulary-company-grab-symbol)))
    ('post-completion
     (when rhombulary-company-delete-suffix-only
       (rhombulary-delete-suffix)))
    ('candidates
     (let ((predicate (unless rhombulary-company-delete-suffix-only
                        (let ((suffix (car rest)))
                          (unless (string-empty-p suffix)
                            (lambda (cell)
                              (string-suffix-p suffix (car cell))))))))
       (all-completions arg (rhombulary-value 'bluebox-lookup-table) predicate)))
    ('kind (rhombulary-sub--kind arg))
    ('meta (rhombulary-sub--meta arg))
    ('doc-buffer
     (let ((str (rhombulary-sub--help arg)))
       (when str
         (company-doc-buffer str))))
    ('quickhelp-string (rhombulary-sub--help arg))
    ('sorted t)))

(defun rhombulary-bounds-of-dotted-symbol-backward ()
  "Return (START . END) of a dot-separated symbol sequence.
Look for it immediately before point. Optionally allow the last
character within bounds to be a dot, provided that it is preceded by
keyword characters."
  (let ((end (point))
        (continue t)
        begin)
    (save-excursion
      (skip-syntax-backward "w_")
      (setq begin (point))
      (while continue
        (if (eq (char-before) ?.)
            (progn
              (backward-char)
              (if (zerop (skip-syntax-backward "w_"))
                  (setq continue nil)
                (setq begin (point))))
          (setq continue nil))))
    (cons begin end)))

(defun rhombulary-bounds-of-dotted-symbol-forward ()
  "Return (START . END) of a dot-separated symbol sequence.
Look for it immediately after point. Optionally allow the first
character within bounds to be a dot, provided that it is followed by
keyword characters."
  (let* ((begin (point))
         (continue t)
         end)
    (save-excursion
      (if (zerop (skip-syntax-forward "w_"))
          (setq end begin)
        (setq end (point))
        (while continue
          (if (eq (char-after) ?.)
              (progn
                (forward-char)
                (if (zerop (skip-syntax-forward "w_"))
                    (setq continue nil)
                  (setq end (point))))
            (setq continue nil)))))
    (cons begin end)))

(defun rhombulary-sub--dotted-symbol-backward ()
  "Extract symbol sequence backward from point."
  (let ((bounds (rhombulary-bounds-of-dotted-symbol-backward)))
    (buffer-substring (car bounds) (cdr bounds))))

(defun rhombulary-sub--dotted-symbol-forward ()
  "Extract symbol sequence forward from point."
  (let ((bounds (rhombulary-bounds-of-dotted-symbol-forward)))
    (buffer-substring (car bounds) (cdr bounds))))

(defun rhombulary-sub--keyword-after-p ()
  "Whether there is a keyword character after point.
Inspect only the character immediately at point, if any. The character
may be either a word or keyword constituent, according to the syntax
table in effect for the buffer."
  (looking-at-p "\\=\\(?:\\sw\\|\\s_\\)"))

(defun rhombulary-sub--keyword-before-p ()
  "Whether there is a keyword character before point.
Inspect only the character immediately before point, if any. The
character may be either a word or keyword constituent, according to the
syntax table in effect for the buffer."
  (when (> (point) (point-min))
    (save-excursion
      (backward-char 1)
      (rhombulary-sub--keyword-after-p))))

(defun rhombulary-company-grab-dotted-symbol ()
  "Like `rhombulary-company-grab-symbol', but allowing dots.
Allow \".\" separators only in some cases, depending on how point is
positioned in relation to them. Return a (PREFIX SUFFIX) tuple. Do not
regard multiple consecutive dots or beginning or ending dots as part of
a symbol sequence. If on the other hand the \".\" character is regarded
a symbol constituent then treat it as such and not as a separator."
  (let ((kw-before (rhombulary-sub--keyword-before-p))
        (kw-after (rhombulary-sub--keyword-after-p)))
    (if kw-before
        (if kw-after
            (list (rhombulary-sub--dotted-symbol-backward)
                  (rhombulary-sub--dotted-symbol-forward))
          (list (rhombulary-sub--dotted-symbol-backward) ""))
      (let ((dot-before (eq (char-before) ?.)))
        (if kw-after
            (if dot-before
                (list (rhombulary-sub--dotted-symbol-backward)
                      (rhombulary-sub--dotted-symbol-forward))
              (list "" (company-grab-symbol-suffix)))
          (let ((dot-after (eq (char-after) ?.)))
            (if (and dot-before (not dot-after))
                (list (rhombulary-sub--dotted-symbol-backward) "")
              (list "" ""))))))))

;;;###autoload
(defun rhombulary-company-dotted (command &optional arg &rest rest)
  "Rhombulary backend for Company, but for dot-separated symbols.
COMMAND and ARG and REST are as documented for Company backends."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'rhombulary-company-dotted))
    ('prefix (rhombulary-sub--record-suffix (rhombulary-company-grab-dotted-symbol)))
    (_ (apply #'rhombulary-company command arg rest))))

;;;###autoload
(defun rhombulary-company-all (command &optional arg &rest rest)
  "Rhombulary backend for Company, but with annotations.
Offers a set of all choices, including annotated duplicate words with
distinct documentation sources. Only completes with a non-empty prefix.
COMMAND and ARG and REST are as documented for Company backends."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'rhombulary-company-all))
    ('prefix
     (let ((result (rhombulary-company-grab-symbol)))
       (unless (equal "" (car result))
         (rhombulary-sub--record-suffix result))))
    ('candidates
     (mapcan
      (lambda (entry)
        (let ((word (car entry))
              (suffix (unless rhombulary-company-delete-suffix-only
                        (let ((suffix (car rest)))
                          (unless (string-empty-p suffix)
                            suffix)))))
          (when (and (string-prefix-p arg word)
                     (or (not suffix) (string-suffix-p suffix word)))
            (let ((choices (cdr entry)))
              (mapcar
               (lambda (choice)
                 (propertize word 'from-doc (car choice)))
               choices)))))
      (rhombulary-value 'bluebox-lookup-table)))
    ('annotation (get-text-property 0 'from-doc arg))
    ;; All the other commands are the same. The 'candidates command will
    ;; just have produced the candidates string list differently.
    (_ (apply #'rhombulary-company command arg rest))))

(defun rhombulary-company-grab-at-exp-symbol ()
  "Like `rhombulary-company-grab-symbol', but for @-prefixed symbols.
If point is at an \"@\"-prefixed symbol, return its prefix without the
first ?@ character, together with any suffix as a (PREFIX SUFFIX) tuple.
Otherwise return nil."
  (when-let* ((bounds (rhombulary-bounds-of-at-exp-symbol-at-point)))
    (let ((middle (point))
          (begin (car bounds))
          (end (cdr bounds)))
      (list (buffer-substring begin middle)
            (buffer-substring middle end)))))

;;;###autoload
(defun rhombulary-company-at-exp (command &optional arg &rest rest)
  "Rhombulary backend for Company, but for @-prefixed symbols.
COMMAND and ARG and REST are as documented for Company backends."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'rhombulary-company-at-exp))
    ('prefix (rhombulary-sub--record-suffix (rhombulary-company-grab-at-exp-symbol)))
    ;; All the other commands are the same. The 'prefix command will
    ;; just have read `arg' differently.
    (_ (apply #'rhombulary-company command arg rest))))

;;;###autoload
(defun rhombulary-company-complete ()
  "Complete only with `rhombulary-company'."
  (interactive)
  (let ((company-backends '(rhombulary-company)))
    (company-complete)))

;;;###autoload
(defun rhombulary-company-complete-all ()
  "Complete only with `rhombulary-company-all'."
  (interactive)
  (let ((company-backends '(rhombulary-company-all)))
    (company-complete)))

;;;###autoload
(defun rhombulary-company-complete-at-exp ()
  "Complete only with `rhombulary-company-at-exp'."
  (interactive)
  (let ((company-backends '(rhombulary-company-at-exp)))
    (company-complete)))

(defun rhombulary-company-capf-complete ()
  "Complete only with `rhombulary-capf'."
  (interactive)
  (let ((company-backends '(company-capf))
        (completion-at-point-functions '(rhombulary-capf)))
    (company-complete)))

(defun rhombulary-company-capf-at-exp-complete ()
  "Complete only with `rhombulary-capf-at-exp'."
  (interactive)
  (let ((company-backends '(company-capf))
        (completion-at-point-functions '(rhombulary-capf-at-exp)))
    (company-complete)))

(provide 'rhombulary-company)

;;; rhombulary-company.el ends here

;; Copyright (C) 2025-2026 Tero Hasu
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program (in the file "LICENSE-GPLv3.txt").  If not,
;; see <https://www.gnu.org/licenses/>.
