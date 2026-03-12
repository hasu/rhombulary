;;; rhombulary-emacs.el --- Emacs integration configuration for Rhombulary  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; This feature provides some configurability for how Rhombulary
;; should interface with Emacs functionality such as `browse-url' and
;; reading minibuffer input.
;;
;; This feature also includes a `rhombulary-compread-ivy-adapt'
;; adapter function for using the third-party `ivy-read' function for
;; minibuffer input with completion. Note that Ivy also provides an
;; `ivy-completing-read', and using that with
;; `rhombulary-compread-default-adapt' is an alternative way of
;; interfacing with Ivy.

;;; Code:

(require 'browse-url)

;;; `rhombulary-browse-url'

(defcustom rhombulary-browse-url-function 'rhombulary-browse-url-maybe-eww
  "The function to use for opening documentation.
Called like `browse-url', but with only its URL argument, while also
setting `rhombulary-browse-url-params' plist for the dynamic scope of
the call, so that its parameter values may affect the behavior of the
function."
  :type 'function
  :risky t
  :group 'rhombulary)

(defvar rhombulary-browse-url-params nil
  "Set for a `rhombulary-browse-url-function' call.
Set for the dynamic extent of the call. Set to a plist of key-value
pairs with information about the context of the call, and the details
included are up to the callers in `rhombulary-doc'. For `interactive'
calls a :prefix argument is also included, although the prefix value of
(4) already carries meaning for some commands, and is in that sense
reserved.")

(defun rhombulary-browse-url-maybe-eww (url)
  "Browse URL.
Do it either with `browse-url', or with EWW, possibly in a new Emacs
window, as influenced by the use case and any prefix argument."
  (let* ((opts rhombulary-browse-url-params)
         (prefix (prefix-numeric-value (plist-get opts :prefix)))
         ;; EWW may not support JS, but opening a direct link to
         ;; documentation for a definition should work well enough.
         (in-emacs (and (>= prefix 16) (plist-get opts :lookup))))
    (if in-emacs
        (let* ((new-window (>= prefix 64))
               (new-window (if browse-url-new-window-flag
                               (not new-window) new-window)))
          (eww-browse-url url new-window))
      (browse-url url))))

(defun rhombulary-browse-url (url &rest params)
  "Open URL for browsing.
Use `rhombulary-browse-url-function' to do it. Any PARAMS plist is
recorded as an addition to any existing `rhombulary-browse-url-params'
for the extent of the call."
  (let ((rhombulary-browse-url-params
         (append params rhombulary-browse-url-params)))
    (funcall rhombulary-browse-url-function url)))

;;; `rhombulary-compread'

(defcustom rhombulary-compread-function 'completing-read
  "Function to use by default for reading string input.
This is for use in the default case, where the use case has no
function listed in `rhombulary-specific-compread-functions'."
  :type 'function
  :risky t
  :group 'rhombulary)

(defcustom rhombulary-specific-compread-functions
  '((source-module ido-completing-read))
  "Functions to use in specific cases.
The use case is expressed as a symbol identifying the kind of use
that is passed to each `rhombulary-compread' call."
  :type '(repeat (list symbol function))
  :risky t
  :group 'rhombulary)

(defcustom rhombulary-compread-function-adapters
  '((ido-completing-read rhombulary-compread-ido-adapt))
  "Functions for adapting calls minibuffer reader functions.
The entries are tried in order until a matching function name is
found, in which case the specified function is used to wrap the
call to the named function in order to adapt its input and output
to what is expected within `rhombulary-compread'. Functions without
adapters are assumed to be compatible with `completing-read'. The
symbol t matches any function."
  :type '(repeat (list symbol function))
  :risky t
  :group 'rhombulary)

(defun rhombulary-compread-default-adapt (read prompt collection &rest plist)
  "Call READ with PROMPT and COLLECTION.
Do argument adaptation according to :use-case in PLIST, assuming
READ to be sufficiently compatible with `completing-read'. Return
the result of the call."
  (let ((require-match
         (pcase-exhaustive (plist-get plist :use-case)
           ('any-word nil)
           ('source-module t))))
    (funcall read prompt collection nil require-match)))

(defun rhombulary-compread-ido-adapt (read prompt collection &rest plist)
  "Call READ with arguments suitable for Ido.
Notably, `ido-completing-read' has not always allowed the choices
to be specified as anything other than a list of strings, and so
possibly convert that argument. The PROMPT, COLLECTION, and PLIST
parameters of this function are as for
`rhombulary-compread-default-adapt'."
  (apply #'rhombulary-compread-default-adapt
         read prompt
         (if (and collection (consp (car collection)))
             (mapcar #'car collection)
           collection)
         plist))

(defun rhombulary-compread-ivy-adapt (read prompt collection &rest plist)
  "Call READ with arguments suitable for `ivy-read'.
The PROMPT, COLLECTION, and PLIST parameters of this function are
as for `rhombulary-compread-default-adapt'."
  (apply #'rhombulary-compread-default-adapt
         (lambda (prompt collection _ require-match)
           (funcall read prompt collection :require-match require-match))
         prompt collection plist))

(defun rhombulary-compread (prompt collection use-case &rest plist)
  "Read minibuffer input for USE-CASE.
PROMPT the user to select a string from COLLECTION. Options may
be specified as PLIST arguments. The PROMPT should normally end
in \": \". COLLECTION would normally be a list of strings, but it
may also be an alist of strings. Return the selected string (or
an alist element) or nil if nothing was selected."
  (let* ((read (if-let* ((entry (assq use-case rhombulary-specific-compread-functions)))
                  (cadr entry)
                rhombulary-compread-function))
         (adapt (or (and-let* (((symbolp read))
                               (entry (assq read rhombulary-compread-function-adapters))
                               ((cadr entry))))
                    (and-let* ((entry (assq t rhombulary-compread-function-adapters))
                               ((cadr entry))))
                    #'rhombulary-compread-default-adapt)))
    (apply adapt read prompt collection :use-case use-case plist)))

(provide 'rhombulary-emacs)

;;; rhombulary-emacs.el ends here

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
