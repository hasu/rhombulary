;;; rhombulary.el --- Racket global name table lookup   -*- lexical-binding: t; -*-

;; Author: Tero Hasu <tero@hasu.is>
;; Package-Requires: ((emacs "28.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; Rhombulary is a utility package for generating Emacs Lisp based
;; definitions for global tables of Racket names, and for looking up
;; names from such tables.
;;
;; THe motivation is to allow fast content completion within Emacs,
;; also including names that are available in installed libraries, but
;; not (yet) `require'd into their scope of use.
;;
;; As the generation of the required static tables is an expensive
;; operation it is only triggered automatically if no seemingly
;; current table yet exists for the user of an Emacs installation,
;; under `user-emacs-directory'. Otherwise regeneration can be
;; triggered on command, perhaps after new libraries or a different
;; version of Racket has been installed.
;;
;; If for some modes one requires different tables, it is possible to
;; set the `rhombulary-configuration-name' buffer locally, along with
;; any other configuration variables that should be altered. This is a
;; way to mode locally use tables other than those generated with the
;; default "generic" configuration. (See also the `rhombulary-config'
;; feature for predefined functions for configuring the generator for
;; Racket and some other Rackety languages.)

;;; Code:

(require 'bytecomp)
(require 'cl-lib)
(require 'seq)

(defgroup rhombulary nil
  "Rhombulary."
  :group 'programming)

(defcustom rhombulary-ranked-language-families '("*")
  "Language families listed by decreasing rank.
Affects inclusion of entries and their ordering. Entries for unlisted
language families are excluded. Each list element should be a language
family name, and the families should be listed in decreasing order of
precedence. As a special case the string \"*\" matches any language
family."
  :type '(repeat string)
  :safe (lambda (lst) (cl-every #'stringp lst))
  :local t
  :group 'rhombulary)

(defcustom rhombulary-ranked-modules nil
  "Module paths listed by decreasing rank.
Affects ordering of entries in generated tables when there are
multiple definitions of the same name exported from different
modules. The listed strings are treated as prefix patterns so
that \"racket\" would also match \"racket/match\", for example."
  :type '(repeat string)
  :safe (lambda (lst) (cl-every #'stringp lst))
  :local t
  :group 'rhombulary)

(defcustom rhombulary-included-modules nil
  "Racket modules to include.
When set to a non-nil value the generated table will not include
symbols from modules that do not match any of the specified
patterns. The patterns are prefix patterns, as for
`rhombulary-ranked-modules'. Wildcards \"*\" and \"**\" may
additionally be used, where only the latter also matches \"/\"
module path component separators."
  :type '(repeat string)
  :safe (lambda (lst) (cl-every #'stringp lst))
  :local t
  :group 'rhombulary)

(defcustom rhombulary-excluded-modules nil
  "Modules to exclude.
Symbols exported from modules of matching names will not be
included in the generated name lookup tables. As for
`rhombulary-included-modules', the patterns are prefix patterns, and
may contain \"*\" and \"**\" wildcards."
  :type '(repeat string)
  :safe (lambda (lst) (cl-every #'stringp lst))
  :local t
  :group 'rhombulary)

(defcustom rhombulary-ranked-as-included-modules nil
  "Whether only ranked modules should be included.
If non-nil then only symbols exported from modules matching
`rhombulary-ranked-modules' prefix patterns will be included. If
`rhombulary-included-modules' is also non-nil then a union of the two
sets of patterns will be used to determine inclusion."
  :type 'boolean
  :safe #'booleanp
  :local t
  :group 'rhombulary)

(defcustom rhombulary-additional-words nil
  "Words to add to the content assist dictionary.
These will be added in addition to the words for which blueboxes
data is available, and they will be added with the highest rank.
Each entry should be given as three strings: the word itself, its
distinguishing source or category specifier (e.g., a module
path), and its (hover) help text."
  :type '(repeat (list (string :tag "Word")
                       (string :tag "From")
                       (string :tag "Help")))
  :safe (lambda (lst)
          (cl-every
           (lambda (elt)
             (pcase elt
               (`(,(pred stringp) ,(pred stringp) ,(pred stringp)) t)))
           lst))
  :local t
  :group 'rhombulary)

(defcustom rhombulary-configuration-name "generic"
  "Generator configuration name.
Used in naming the Emacs Lisp file and the definitions it contains. The
identifier should be different for different generator configurations,
also consisting of `rhombulary-ranked-language-families',
`rhombulary-included-modules', `rhombulary-excluded-modules',
`rhombulary-ranked-modules', `rhombulary-ranked-as-included-modules',
and `rhombulary-additional-words'."
  :type 'string
  :safe #'rhombulary-configuration-name-p
  :local t
  :group 'rhombulary)

(defcustom rhombulary-generator-output-directory
  (expand-file-name "rhombulary" user-emacs-directory)
  "Output directory for generated Emacs Lisp."
  :type 'directory
  :risky t
  :group 'rhombulary)

(defcustom rhombulary-language-family nil
  "Documentation language family.
Intended to be set buffer (or mode) locally to reflect the language
being edited. May affect documentation search result ordering and
browsing navigation, and is included in URLs as the query parameter
\"fam\". Example values include \"Racket\", \"Rhombus\", and
\"Zuo\". (See the results of calling the get-language-families function
in Racket to see the available families in a Racket installation.)"
  :type '(choice
          (string :tag "Family")
          (const :tag "None" nil))
  :safe #'string-or-null-p
  :local t
  :group 'rhombulary)

(defcustom rhombulary-language-family-root nil
  "Documentation language family root.
Could be set globally to reflect one's preference, or perhaps buffer (or
mode) locally according to the language being edited. May affect
documentation browsing navigation, and is included in URLs as the query
parameter \"famroot\". An example value is \"rhombus\". (See the results
of calling the get-language-families function in Racket to see the
available family roots in a Racket installation.)"
  :type '(choice
          (string :tag "Root")
          (const :tag "None" nil))
  :safe #'string-or-null-p
  :local t
  :group 'rhombulary)

(defcustom rhombulary-language-family-function nil
  "Documentation language family determining function.
Used if non-nil, and should return nil for undetermined, a FAMILY name
string, or a (FAMILY . ROOT) pair. Any results returned by the function
take precedence over configured `rhombulary-language-family' and
`rhombulary-language-family-root' values."
  :type '(choice
          (function :tag "Function")
          (const :tag "None" nil))
  :safe #'null
  :risky t
  :group 'rhombulary)

(defcustom rhombulary-racket-program
  (or (and (boundp 'racket-program)
           (symbol-value 'racket-program))
      (if (eq 'windows-nt system-type) "Racket.exe" "racket"))
  "The Racket program with which to run the generator.
The `rhombulary-generator-program' is run with the specified
executable. If the file name is not absolute then the value of
the variable `exec-path' is used as a search path to look for the
executable. The default is to use the value of the
`racket-program' variable, if any, for compatibility with
`racket-mode'. If left as nil then `rhombulary-generate' does
nothing."
  :type 'file
  :risky t
  :group 'rhombulary)

(defcustom rhombulary-generator-program
  (let* ((el-file (locate-library "rhombulary.el"))
         (dir (and el-file (file-name-directory el-file)))
         (rkt-file (expand-file-name
                    "rhombulary-cli.rkt"
                    (and dir (file-directory-p dir) dir))))
    (and (file-exists-p rkt-file) rkt-file))
  "Dictionary generator program path.
Specified as an absolute path of the Racket program. Must be set
appropriately for dictionary (re)generation to be possible with
the `rhombulary-generate' command. Normally this variable need not
be configured, as the program would typically be found on the
`load-path' if this Emacs Lisp feature is."
  :type 'file
  :risky t
  :group 'rhombulary)

(defconst rhombulary-configuration-name-re "\\`[a-z][a-z0-9-]+\\'"
  "Regexp for configuration name matching.")

(defun rhombulary-configuration-name-p (value)
  "Whether VALUE is a valid configuration name."
  (and (stringp value)
       (let ((case-fold-search nil))
         (string-match-p rhombulary-configuration-name-re value))))

(defun rhombulary-configuration-name ()
  "Return validated configuration name."
  (unless (rhombulary-configuration-name-p rhombulary-configuration-name)
    (error "Expected identifier of format %s for configuration name: %S"
           rhombulary-configuration-name-re rhombulary-configuration-name))
  rhombulary-configuration-name)

(defun rhombulary-set-language-family (&optional family root)
  "Set language FAMILY and family ROOT.
Set them to the specified values, buffer locally."
  (setq rhombulary-language-family family
        rhombulary-language-family-root root))

(defun rhombulary-language-family->root (family)
  "Get language family root for FAMILY, or nil."
  (when-let* ((family)
              (families (rhombulary-value 'language-families))
              (entry (assoc family families)))
    (cadr entry)))

(defun rhombulary-language-family ()
  "Resolve currently effective language family."
  (if-let* ((rhombulary-language-family-function)
            (dyn (funcall rhombulary-language-family-function)))
      (if (stringp dyn) dyn (car dyn))
      rhombulary-language-family))

(defun rhombulary-language-family+root ()
  "Resolve currently effective language family and root.
Return them as a pair."
  (if-let* ((rhombulary-language-family-function)
            (dyn (funcall rhombulary-language-family-function)))
      (pcase-exhaustive dyn
        ((pred consp) dyn)
        ((pred stringp) (cons dyn (or (rhombulary-language-family->root dyn)
                                      rhombulary-language-family-root))))
    (cons rhombulary-language-family
          (or rhombulary-language-family-root
              (rhombulary-language-family->root rhombulary-language-family)))))

(defun rhombulary-quote-string (str)
  "Double quote STR to preserve it literally for Racket.
Insert escapes only for the most special of characters to avoid
incompatible escapes being inserted. Otherwise assume that UTF-8
characters are used and get preserved as is."
  (concat "\""
          (replace-regexp-in-string
           (rx (any ?\\ ?\" ?\n))
           (lambda (m-str)
             (pcase m-str
               ("\\" "\\\\")
               ("\"" "\\\"")
               ("\n" "\\n")))
           str t t)
          "\""))

(defun rhombulary-sub--racket-data-file ()
  "Name the generated Emacs Lisp file.
Return the complete path of the file that is
generated by `rhombulary-generate'."
  (expand-file-name
   (format "rhombulary-%s-data.el" (rhombulary-configuration-name))
   rhombulary-generator-output-directory))

(defun rhombulary-unicode-string-p (obj)
  "Whether OBJ is a Unicode string.
If so, then it can be encoded in UTF-8 to serialize it as
unibyte."
  (if (multibyte-string-p obj)
      (seq-every-p (lambda (ch) (<= ch #x10ffff)) obj)
    ;; If it is unibyte then it must be all ASCII in order for it to
    ;; be a character string rather than a (raw) byte string.
    (seq-every-p (lambda (ch) (<= ch 127)) obj)))

(defun rhombulary-sub--to-racket (exp)
  "Turn Lisp expression EXP into a Racket one.
Return the Racket expression as a string. The result is a data
expression, but not necessarily self-quoting. Raise an `error'
for any expression that is not allowed. Only lists and strings
are."
  (pcase-exhaustive exp
    ((pred stringp)
     (if (rhombulary-unicode-string-p exp)
         (rhombulary-quote-string exp)
       (error "String %S has characters outside Unicode range" exp)))
    ((pred listp)
     (concat "("
             (mapconcat
              (lambda (elt) (rhombulary-sub--to-racket elt))
              exp " ")
             ")"))
    (`true "#t")
    (`false "#f")))

;;;###autoload
(defun rhombulary-generate (&optional file report)
  "Generate word lookup tables in Emacs Lisp.
Use `rhombulary-racket-program' to run the
`rhombulary-generator-program'. Run it with the current generator
configuration, as in effect for the dynamic extent of the call. Generate
the Emacs Lisp file. Use FILE name as specified, or the default name
otherwise. Return the name on success. On generator program failure just
return nil, or optionally REPORT an `error' and leave any (possibly
partially) generated file intact."
  (interactive)
  (when (and rhombulary-racket-program rhombulary-generator-program)
    (let* ((out-file (or file (rhombulary-sub--racket-data-file)))
           (rkt-opts
            ;; These values need collecting before we switch to a
            ;; temporary buffer in case some of them are buffer local.
            `((configuration-name . ,(rhombulary-configuration-name))
              (ranked-language-families . ,rhombulary-ranked-language-families)
              (ranked-modules . ,rhombulary-ranked-modules)
              (included-modules . ,rhombulary-included-modules)
              (excluded-modules . ,rhombulary-excluded-modules)
              (ranked-as-included-modules . ,(if rhombulary-ranked-as-included-modules 'true 'false))
              (additional-words . ,rhombulary-additional-words)
              (write-elisp-tables-to-file . ,out-file))))
      (with-temp-buffer
        (mapc (lambda (k-v)
                (insert "(" (symbol-name (car k-v)) " '"
                        (rhombulary-sub--to-racket (cdr k-v)) ")\n"))
              rkt-opts)
        (let* ((opt "--input-eval")
               (input-string (buffer-string))
               (ret (let ((coding-system-for-write 'utf-8))
                      (call-process-region
                       nil nil ;; START END
                       rhombulary-racket-program ;; PROGRAM
                       t t nil ;; DELETE BUFFER DISPLAY
                       rhombulary-generator-program opt))))
          (if (= 0 ret)
              out-file
            (when report
	      (error "Command failed: %s %s %s <<EOF %s EOF (exit: %d): %s"
                     rhombulary-racket-program rhombulary-generator-program opt
	             input-string ret (buffer-string)))
            ;; Delete possibly partially generated file. No error is
            ;; signaled by `delete-file' if the file does not exist.
            (prog1 nil (delete-file out-file))))))))

(defun rhombulary-file-current-p (target source &optional report)
  "Whether TARGET file is current relative to SOURCE.
If TARGET does not exist it is not current. If it does exist, but
is older than SOURCE, then it is not current. If SOURCE does not
exist then consider TARGET as current, returning the symbol
`no-source' instead of t. Optionally REPORT on missing SOURCE."
  (let ((s-a (if source
                 (file-attributes source)
               (when report
                 (error "Source file for %s unspecified" target)))))
    (if (not s-a)
        (if report
            (error "Source file %s does not exist" source)
          (and (file-exists-p target) 'no-source))
      (let ((t-a (file-attributes target)))
        (and t-a
             (not (time-less-p
                   ;; The accessor `file-attribute-modification-time'
                   ;; is only available in Emacs 26.1 and later.
                   (file-attribute-modification-time t-a)
                   (file-attribute-modification-time s-a))))))))

(defun rhombulary-generate-if-uncurrent (&optional file report)
  "Call `rhombulary-generate' if FILE is uncurrent.
Use FILE name as specified, or the default name otherwise. On
success return the name of a current \".el\" or \".elc\" file for
loading. Otherwise return nil, or raise an `error' if asked to
REPORT errors. The currentness check is only based on timestamps,
and not generator configuration or effective Racket
installation."
  (let* ((file (or file (rhombulary-sub--racket-data-file)))
         (base-file (string-remove-suffix ".el" file))
         (el-file (concat base-file ".el"))
         (el-is-current (rhombulary-file-current-p el-file rhombulary-generator-program report)))
    (unless el-is-current
      (if (not rhombulary-racket-program)
          (when report
            (error "Racket program not configured: `rhombulary-racket-program'"))
        (setq el-is-current (rhombulary-generate el-file report))))
    (when el-is-current
      (let* ((elc-file (concat base-file ".elc"))
             (elc-is-current (rhombulary-file-current-p elc-file el-file report)))
        (if (or elc-is-current
                (or (byte-compile-file el-file)
                    (when report
                      (error "Byte-compilation of %s failed" el-file))))
            elc-file
          el-file)))))

;;;###autoload
(defun rhombulary-load (&optional report generated-file)
  "Load generated data file.
Do that to evaluate its definitions. If GENERATED-FILE is non-nil then
`load' that file directly. Otherwise load the default data file, running
the generator and byte-compiler first if the file does not yet exist or
is not current. Return the name of the `load'ed file on success.
Optionally REPORT any error, also for an `interactive' call, or
alternatively return nil."
  (interactive (list t))
  (let ((file (or generated-file
                  (rhombulary-generate-if-uncurrent
                   (rhombulary-sub--racket-data-file)
                   report))))
    (when file
      (when (load file (not report) nil t t)
        file))))

(defun rhombulary-value (short-var &optional report)
  "Look up a value for a generated constant.
The SHORT-VAR should be a symbol, for example one of `doc-dir',
`user-doc-dir', `url-lookup-table', or `bluebox-lookup-table'. If there
is no definition then try to load it, with an optional error REPORT on
failure. Otherwise just return nil."
  (let* ((var (intern (concat "rhombulary-" rhombulary-configuration-name
                              "-" (symbol-name short-var)))))
    (if (boundp var)
        (symbol-value var)
      (when (rhombulary-load report)
        (if (boundp var)
            (symbol-value var)
          (when report
            (error "Missing definition for constant %s" var)))))))

;;;###autoload
(defun rhombulary-reload (&optional report)
  "Regenerate and load the data file.
Run generator unconditionally to generate the default data file, and on
success run the byte-compiler and `rhombulary-load' the file. On
success, return the name of the loaded file on success. On failure
return nil, or optionally REPORT an `error', also when called
interactively."
  (interactive (list t))
  (let ((generated-file (rhombulary-generate nil report)))
    (rhombulary-load report generated-file)))

(provide 'rhombulary)

;;; rhombulary.el ends here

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
