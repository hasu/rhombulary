;;; rhombulary-company.el --- Company completion support for Rhombulary  -*- lexical-binding: t; -*-

;; Author: Tero Hasu <tero@hasu.is>
;; Package-Requires: (company rhombulary)
;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; This package defines a `company-rhombulary' Company backend for Racket
;; name completion based on Rhombulary managed name tables.
;;
;; A `company-rhombulary-at-exp' variant of the backend is also included
;; to support the Scribble "@" syntax.
;;
;; A `company-rhombulary-dotted' variant of the backend is also
;; included to support qualified ("." separated) Rhombus names.
;;
;; A `company-rhombulary-all' variant of the `company-rhombulary'
;; backend is also included to support completion of definitions of
;; the same name, which can be useful for looking up the different
;; help strings, even though the actual completion is the same.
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
;; The `company-rhombulary-all' backend additionally supports the
;; `annotation' command for disambiguation of completions of the same
;; name.

;;; Code:

(require 'company)
(require 'rhombulary) ;; for `rhombulary-value'
(require 'rhombulary-capf)

(defun rhombulary-company-grab-symbol ()
  "Like `company-grab-symbol', but grab a full symbol.
Grab even if the point is in the middle of a symbol, and return (PREFIX
SUFFIX), either of which may be the empty string. Note that the
definition of what is considered a symbol depends on the syntax class
definitions in effect."
  (let ((middle (point))
        (end (save-excursion
               (skip-syntax-forward "w_")
               (point)))
        (begin (save-excursion
                 (skip-syntax-backward "w_")
                 (point))))
    (list (buffer-substring begin middle)
          (buffer-substring middle end))))

(defun rhombulary-delete-symbol-suffix ()
  "Delete any symbol suffix past point."
  (let ((beg (point))
        (end (progn (skip-syntax-forward "w_") (point))))
    (delete-region beg end)))

;;;###autoload
(defun company-rhombulary (command &optional arg &rest ignored)
  "Rhombulary backend for Company.
COMMAND and ARG are as documented for Company backends, and any
remaining arguments are IGNORED."
  (interactive (list 'interactive))
  (ignore ignored)
  (pcase command
    ('interactive (company-begin-backend 'company-rhombulary))
    ('init
     ;; This calls `rhombulary-load' if necessary, and raises an error if
     ;; that fails, which will lead to this Company backend being
     ;; disabled.
     (rhombulary-value 'bluebox-lookup-table t))
    ('prefix (rhombulary-company-grab-symbol))
    ('post-completion (rhombulary-delete-symbol-suffix))
    ('candidates
     (all-completions arg (rhombulary-value 'bluebox-lookup-table)))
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
Look for it immediately before point."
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
Look for it immediately after point."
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

(defun rhombulary-company-grab-dotted-symbol ()
  "Like `company-grab-symbol', but allowing \".\" separators.
If point is at the end of a sequence of dot-separated symbols, or
positioned after a dot in such a sequence, return the sequence (or
sub-sequence) as a (PREFIX SUFFIX) tuple of strings around point.
Otherwise return nil. Do not regard multiple consecutive dots or
beginning or ending dots as part of a symbol sequence."
  (cond
   ((looking-at "\\_>" t)
    (list
     (let ((bounds (rhombulary-bounds-of-dotted-symbol-backward)))
       (buffer-substring (car bounds) (cdr bounds)))
     ""))
   ((eq (char-before) ?.)
    (list
     (let ((bounds (rhombulary-bounds-of-dotted-symbol-backward)))
       (buffer-substring (car bounds) (cdr bounds)))
     (let ((bounds (rhombulary-bounds-of-dotted-symbol-forward)))
       (buffer-substring (car bounds) (cdr bounds)))))))

;;;###autoload
(defun company-rhombulary-dotted (command &optional arg &rest ignored)
  "Rhombulary backend for Company, but for dot-separated symbols.
COMMAND and ARG are as documented for Company backends, and any
remaining arguments are IGNORED."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'company-rhombulary-dotted))
    ('prefix (rhombulary-company-grab-dotted-symbol))
    (_ (apply #'company-rhombulary command arg ignored))))

;;;###autoload
(defun company-rhombulary-all (command &optional arg &rest ignored)
  "Rhombulary backend for Company, but with annotations.
Offers a set of all choices, including annotated duplicate words with
distinct documentation sources. Only completes at the end of a symbol.
COMMAND and ARG are as documented for Company backends, and any
remaining arguments are IGNORED."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'company-rhombulary-all))
    ('prefix
     (when (looking-at "\\_>" t)
       (company-grab-symbol)))
    ('post-completion nil)
    ('candidates
     (mapcan
      (lambda (entry)
        (let ((word (car entry)))
          (when (string-prefix-p arg word)
            (let ((choices (cdr entry)))
              (mapcar
               (lambda (choice)
                 (propertize word 'from-doc (car choice)))
               choices)))))
      (rhombulary-value 'bluebox-lookup-table)))
    ('annotation (get-text-property 0 'from-doc arg))
    ;; All the other commands are the same. The 'candidates command will
    ;; just have produced the candidates string list differently.
    (_ (apply #'company-rhombulary command arg ignored))))

(defun rhombulary-company-grab-at-exp-symbol ()
  "Like `company-grab-symbol', but for @-prefixed symbols.
If point is at an \"@\"-prefixed symbol, return it as a (PREFIX SUFFIX)
tuple of strings without the first ?@ character. Otherwise return nil."
  (let ((begin (save-excursion
                 (skip-syntax-backward "w_")
                 (when (eq (char-before) ?@)
                   (point)))))
    (when begin
      (let ((end (save-excursion
                   (skip-syntax-forward "w_")
                   (point)))
            (middle (point)))
        (list (buffer-substring begin middle)
              (buffer-substring middle end))))))

;;;###autoload
(defun company-rhombulary-at-exp (command &optional arg &rest ignored)
  "Rhombulary backend for Company, but for @-prefixed symbols.
COMMAND and ARG are as documented for Company backends, and any
remaining arguments are IGNORED."
  (interactive (list 'interactive))
  (pcase command
    ('interactive (company-begin-backend 'company-rhombulary-at-exp))
    ('prefix (rhombulary-company-grab-at-exp-symbol))
    ;; All the other commands are the same. The 'prefix command will
    ;; just have read `arg' differently.
    (_ (apply #'company-rhombulary command arg ignored))))

;;;###autoload
(defun rhombulary-company-complete ()
  "Complete only with `company-rhombulary'."
  (interactive)
  (let ((company-backends '(company-rhombulary)))
    (company-complete)))

;;;###autoload
(defun rhombulary-company-complete-all ()
  "Complete only with `company-rhombulary-all'."
  (interactive)
  (let ((company-backends '(company-rhombulary-all)))
    (company-complete)))

;;;###autoload
(defun rhombulary-company-complete-at-exp ()
  "Complete only with `company-rhombulary-at-exp'."
  (interactive)
  (let ((company-backends '(company-rhombulary-at-exp)))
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
