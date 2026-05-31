;;; rhombulary-capf.el --- Rhombulary `completion-at-point-functions'  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; This feature defines `completion-at-point' functions to do name
;; completion based on Rhombulary managed name tables. The CAPF for
;; regular identifier syntax is `rhombulary-capf'.
;;
;; A `rhombulary-capf-at-exp' variant CAPF is also included to support
;; the Scribble "@" syntax.
;;
;; If used with Company's `company-capf' backend the functions here
;; should provide roughly the same information as the Rhombulary
;; Company backends do. Notably, the :company-doc-buffer,
;; :company-docsig (corresponding to Company backend 'meta data), and
;; :company-kind attributes are supported to the same extent that
;; the `rhombulary-company' feature supports them.
;;
;; If these CAPFs are used together with `company-quickhelp-mode' it
;; may be worthy of note that `company-capf' does not implement the
;; 'quickhelp-string command, and so while showing of hover help may
;; still work, the text acquisition will probably have to happen more
;; indirectly and intrusively via a :company-doc-buffer. We
;; nonetheless include a :company-quickhelp property here for
;; completeness, as it is naturally possible to patch `company-capf'
;; to pass that information through if that is desired.

;;; Code:

(require 'rhombulary) ;; for `rhombulary-value'
(require 'seq)
(require 'subr-x)

(defcustom rhombulary-company-kind-mapping
  '(("class" . class)
    ("constructor" . constructor)
    ("directive" . keyword)
    ("interface" . interface)
    ("keyword" . keyword)
    ("literal" . keyword)
    ("method" . method)
    ("mixin" . class)
    ("module" . module)
    ("parameter" . variable)
    ("procedure" . function)
    ("signature" . interface)
    ("struct" . struct)
    ("syntax" . keyword)
    ("syntax class" . type-parameter)
    ("value" . constant))
  "Recognized definition kinds and their Company IDs.
A mapping of Scribble kinds to Company kinds. Scribbled documentation
uses decorative labels like \"procedure\" or \"syntax\" to describe
definitions, while Company uses keys from the
`company-vscode-icons-mapping'. If no mapping is defined then the
backend shall return `rhombulary-company-default-kind' for `kind'."
  :type '(repeat (cons (string :tag "Scribble")
                       (symbol :tag "Company ")))
  :safe (lambda (lst)
          (seq-every-p
           (lambda (elt)
             (pcase elt
               (`(,(pred stringp) . ,(pred symbolp)) t)))
           lst))
  :group 'rhombulary)

(defcustom rhombulary-company-default-kind nil
  "Default kind to use when there is no mapping.
A default kind for a definition, for when a Scribble manual decorative
label is not listed in `rhombulary-company-kind-mapping'."
  :type 'symbol
  :safe #'symbolp
  :group 'rhombulary)

(defun rhombulary-sub--kind (word)
  "Get a `kind' for dictionary WORD.
Return the kind as a symbol, or nil if it cannot be determined."
  (let ((entry (assoc word (rhombulary-value 'bluebox-lookup-table))))
    (when entry
      (let* ((from-doc (get-text-property 0 'from-doc word))
             (best (if from-doc
                       (assoc from-doc (cdr entry))
                     (cadr entry))))
        (when best
          (let* ((help (cadr best))
                 (term (let ((i (string-search "\n" help))) ;; from Emacs 28.1
                         (string-trim-right (if i (substring help 0 i) help))))
                 (pair (assoc term rhombulary-company-kind-mapping)))
            (if pair
                (cdr pair)
              rhombulary-company-default-kind)))))))

(defun rhombulary-sub--line (str)
  "Extract the first line of STR."
  (let ((i (string-search "\n" str)))
    (if i (substring str 0 i) str)))

(defun rhombulary-sub--balanced (str)
  "Parse a parenthesized () expression from STR.
Return a STR prefix ending at the last character of it. Return nil if
there are none."
  (let* ((opens 0) found
         (prefix
          (seq-take-while
           (lambda (ch)
             (unless found
               (cl-case ch
                 (40 (setq opens (1+ opens)))
                 (41 (when (zerop (setq opens (1- opens)))
                       (setq found t))))
               t))
           str)))
    (and found prefix)))

(defun rhombulary-sub--meta (word)
  "Get a short description for dictionary WORD.
Return a brief signature description if can reasonably confidently find
and extract it from the full help text. Otherwise return nil."
  (let ((entry (assoc word (rhombulary-value 'bluebox-lookup-table))))
    (when entry
      (let* ((from-doc (get-text-property 0 'from-doc word))
             (best (if from-doc
                       (assoc from-doc (cdr entry))
                     (cadr entry))))
        (when best
          (let* ((help (cadr best))
                 (i (string-search "\n" help)))
            (when i
              (let ((str (string-trim (substring help i))))
                (unless (string-empty-p str)
                  (let ((sig (if (= (aref str 0) 40)
                                 (rhombulary-sub--balanced str)
                               (rhombulary-sub--line str))))
                    (when sig
                      (string-clean-whitespace sig))))))))))))

(defun rhombulary-sub--help (word)
  "Get a help string for WORD, if any."
  (let ((entry (assoc word (rhombulary-value 'bluebox-lookup-table))))
    (when entry
      (let* ((from-doc (get-text-property 0 'from-doc word))
             (best (if from-doc
                       (assoc from-doc (cdr entry))
                     (cadr entry))))
        (when best
          (let ((help (cadr best)))
            (concat "[ " (or (caddr best) (car best)) " ]\n" help)))))))

(defun rhombulary-sub--doc-buffer (word)
  "Open help in a buffer for WORD, if any.
Only do that if the `company-doc-buffer' function is defined."
  (when (fboundp 'company-doc-buffer)
    (let ((str (rhombulary-sub--help word)))
      (when str
        (funcall 'company-doc-buffer str)))))

(defconst rhombulary-capf-props
  (list
   :category 'rhombulary-symbol
   :exclusive 'no
   :company-kind 'rhombulary-sub--kind
   :company-docsig 'rhombulary-sub--meta
   :company-doc-buffer 'rhombulary-sub--doc-buffer
   :company-quickhelp 'rhombulary-sub--help)
  "The property list returned by the CAPFs.")

(defun rhombulary-bounds-of-symbol-at-point ()
  "Like `bounds-of-thing-at-point' for a symbol, but simpler.
Return (START . END) positions, which may be the same if there is no
symbol at point."
  (let ((end (save-excursion
               (skip-syntax-forward "w_")
               (point)))
        (start (save-excursion
                 (skip-syntax-backward "w_")
                 (point))))
    (cons start end)))

(defun rhombulary-bounds-of-at-exp-symbol-at-point ()
  "Like `bounds-of-thing-at-point' for a symbol, but simpler.
Return (START . END) positions, excluding the \"@\" prefix, or nil if
there is no such prefix. Any \"@\" must appear before the cursor
position."
  (let* ((middle (point))
         (start (save-excursion
                  (skip-syntax-backward "w_")
                  (let ((p (point)))
                    (if (eq (char-before) ?@)
                        p
                      (when (and (< p middle) (eq (char-after) ?@))
                        (1+ p)))))))
    (when start
      (let ((end (save-excursion
                   (skip-syntax-forward "w_")
                   (point))))
        (cons start end)))))

;;;###autoload
(defun rhombulary-capf ()
  "Rhombulary CAPF.
Do a prefix search of the symbol at point from a generated dictionary.
Do not complete if there is no symbol at point."
  (let ((bounds (rhombulary-bounds-of-symbol-at-point)))
    (unless (= (point) (car bounds) (cdr bounds))
      (when-let* ((table (rhombulary-value 'bluebox-lookup-table)))
        `(,(car bounds) ,(cdr bounds) ,table ,@rhombulary-capf-props)))))

;;;###autoload
(defun rhombulary-capf-at-exp ()
  "Rhombulary CAPF, but for @-prefixed symbols.
Do not complete if there is no \"@\" prefix."
  (when-let* ((bounds (rhombulary-bounds-of-at-exp-symbol-at-point))
              (table (rhombulary-value 'bluebox-lookup-table)))
    `(,(car bounds) ,(cdr bounds) ,table ,@rhombulary-capf-props)))

(provide 'rhombulary-capf)

;;; rhombulary-capf.el ends here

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
