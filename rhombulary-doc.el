;;; rhombulary-doc.el --- Documentation lookup utilities  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;;
;; This feature includes autoloadable commands for looking up
;; documentation.
;;
;; A command that is particularly convenient to input is
;; `rhombulary-doc-symbol-at-point', which directly opens
;; documentations for the `symbol-at-point', provided that it appears
;; in the applicable Rhombulary name table. Otherwise the command
;; falls back to a `rhombulary-doc-search' for the symbol.
;;
;; Another available command is `rhombulary-doc-chosen-symbol', which
;; presents a choice list of documented symbols, and opens
;; documentation for the chosen one, if any. If the used
;; `completing-read' function also allows for entering text that is
;; not in the list of choices, then for such entered text a
;; `rhombulary-doc-search' is opened instead.
;;
;; The simplest of the commands is `rhombulary-doc-search',
;; which queries for a search string and opens the search in a
;; browser. The naming reflects the command's similarity to the
;; `racket-documentation-search' command defined by racket-mode.

;;; Code:

(require 'rhombulary)
(require 'rhombulary-emacs)
(require 'seq)
(require 'subr-x)

(defun rhombulary-language-family ()
  "Resolve currently effective language family."
  (if rhombulary-language-family-function
      (funcall rhombulary-language-family-function)
    rhombulary-language-family))

(defun rhombulary-doc-dir-exists-p (dir)
  "Whether DIR exists with an \"index.html\" file."
  (and (file-directory-p dir)
       (file-exists-p (expand-file-name "index.html" dir))))

(defun rhombulary-doc-dir ()
  "Get PLT_Root directory, if any."
  (seq-some
   (lambda (sym)
     (when-let* ((dir (rhombulary-value sym)))
       (when (rhombulary-doc-dir-exists-p dir)
         (file-name-as-directory dir))))
   '(user-doc-dir doc-dir)))

(defun rhombulary-build-url (path &optional query anchor plt-root)
  "Build a file: URL from PATH, QUERY, and ANCHOR.
QUERY is as accepted by `url-build-query-string', and ANCHOR is an
optional string. Use any specified PLT-ROOT as the PLT_Root query
parameter."
  (when-let* ((plt-root (or plt-root (rhombulary-doc-dir))))
    (push (list 'PLT_Root plt-root) query))
  (when-let* ((famroot rhombulary-language-family-root))
    (push (list 'famroot famroot) query))
  (when-let* ((fam (rhombulary-language-family)))
    (push (list 'fam fam) query))
  (concat
   "file://"
   path
   (if query (concat "?" (url-build-query-string query nil t)))
   (if anchor (concat "#" anchor) "")))

(defun rhombulary-doc-search-query-url (string)
  "Return an URL for searching for STRING.
The returned search URL is for the installed Racket docs,
preferring the user-specific directory if it exists. Return nil
if no documentation location is known."
  (when-let* ((doc-dir (rhombulary-doc-dir)))
    (rhombulary-build-url
     (expand-file-name "search/index.html" doc-dir)
     `((q ,string)))))

;;;###autoload
(defun rhombulary-doc-search (string &optional prefix)
  "Search Racket docs with the specified query STRING.
When called interactively prompt for the string. A PREFIX argument may
be given, and may carry meaning in the context of opening the
documentation."
  (interactive "sSearch Racket docs for: \nP")
  (when string
    (rhombulary-browse-url
     (rhombulary-doc-search-query-url string)
     :prefix prefix :search string)))

(defun rhombulary-doc-for-string (string &optional select)
  "Open Racket documentation for STRING.
If not found from the symbol table then open a search for the
string instead. If multiple entries are found then optionally
allow the user to SELECT between them, and otherwise just open
documentation for the most highly ranked one."
  (if-let* ((table (rhombulary-value 'url-lookup-table))
            (entry (assoc string table))
            (cands (cdr entry))
            (best (if (not (and select (cdr cands)))
                      (car cands)
                    (when-let* ((k (rhombulary-compread
                                    (format "Symbol '%s' source: " string)
                                    cands 'source-module)))
                      (assoc k cands))))
            (path (cadr best)))
      (let* ((anchor (caddr best))
             (plt-root (rhombulary-doc-dir))
             (url (rhombulary-build-url path nil anchor plt-root)))
        (rhombulary-browse-url url :lookup string :path path :anchor anchor))
    (when (and string (not (string-empty-p string)))
      (rhombulary-doc-search string))))

;;;###autoload
(defun rhombulary-doc-symbol-at-point (&optional select prefix)
  "Open Racket documentation for symbol at point.
If not found from the symbol table then open a search for the symbol
instead. If multiple entries are found then optionally allow the user to
SELECT between them, and otherwise just open documentation for the most
highly ranked one. When called interactively one \\[universal-argument]
PREFIX argument implies SELECT."
  (interactive
   (let ((prefix current-prefix-arg))
     (list (equal prefix '(4)) prefix)))
  (let ((symbol (symbol-at-point)))
    ;; In principle the symbol nil could appear in the table, but we
    ;; do not support looking for it.
    (when symbol
      (let* ((string (symbol-name symbol))
             (rhombulary-browse-url-params (list :prefix prefix)))
        (rhombulary-doc-for-string string select)))))

;;;###autoload
(defun rhombulary-doc-chosen-symbol (&optional select prefix)
  "Open Racket documentation for chosen symbol.
Present a choice of documented symbols from which to choose. Possibly
also allow an unlisted name to be entered, in which case open a search
for that string instead. If multiple entries are found then optionally
allow the user to SELECT between them, and otherwise just open
documentation for the most highly ranked one. When called interactively
one \\[universal-argument] PREFIX argument implies SELECT."
  (interactive
   (let ((prefix current-prefix-arg))
     (list (equal prefix '(4)) prefix)))
  (when-let* ((table (rhombulary-value 'url-lookup-table))
              (string (rhombulary-compread
                       (format "Symbol (%s): " rhombulary-configuration-name)
                       table 'any-word)))
    (let ((rhombulary-browse-url-params
           (list :prefix prefix :lookup string)))
      (rhombulary-doc-for-string string select))))

(provide 'rhombulary-doc)

;;; rhombulary-doc.el ends here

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
