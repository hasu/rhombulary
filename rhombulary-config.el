;;; rhombulary-config.el --- Language-specific Rhombulary configurations  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; See the end of this file for licensing information.

;;; Commentary:
;; A feature containing a `rhombulary-define-config' facility for
;; defining language specific that are user customizable via the Emacs
;; customization facility.
;;
;; Predefined configuration variable sets are included for Racket and
;; Zuo, and so with this feature loaded one can for example
;;
;;   (customize-group 'rhombulary-racket)
;;   (customize-group 'rhombulary-zuo)
;;
;; The suggested way of applying a (possibly customized) configuration
;; is to add a call to `rhombulary-configure/racket' in a Racket mode
;; hook, for example, and similarly for other languages for which a
;; configuration applying function has been defined.

;;; Code:

(require 'rhombulary)

(defmacro rhombulary-define-config (lang rlf rm im em raim aw)
  "Define a generator configuration for a language.
LANG is a language name (e.g., \"Rhombus\"). RLF, RM, IM, EM, RAIM, and
AW are expressions giving the LANG specific initial values of the
configuration parameters `rhombulary-ranked-language-families',
`rhombulary-ranked-modules', `rhombulary-included-modules',
`rhombulary-excluded-modules', `rhombulary-ranked-as-included-modules',
and `rhombulary-additional-words'."
  (let* ((name (downcase lang))
         (name (save-match-data
                 (while (string-match "[^a-z0-9-]+" name)
                   (setq name (replace-match "-" t t name)))
                 name))
         (group (intern (concat "rhombulary-" name)))
         (rlf-sym (intern (concat "rhombulary-ranked-language-families/" name)))
         (rm-sym (intern (concat "rhombulary-ranked-modules/" name)))
         (im-sym (intern (concat "rhombulary-included-modules/" name)))
         (em-sym (intern (concat "rhombulary-excluded-modules/" name)))
         (raim-sym (intern (concat "rhombulary-ranked-as-included-modules/" name)))
         (aw-sym (intern (concat "rhombulary-additional-words/" name))))
    `(progn
       (defgroup ,group nil
         ,(concat "Rhombulary configuration for " lang ".")
         :group 'rhombulary)

       (defcustom ,rlf-sym
         ,rlf
         ,(concat "Language families and their ordering for " lang ".\n"
                  "See `rhombulary-ranked-language-families'.")
         :type '(repeat string)
         :group ',group)

       (defcustom ,rm-sym
         ,rm
         ,(concat "Module path ordering for " lang ".\n"
                  "See `rhombulary-ranked-modules'.")
         :type '(repeat string)
         :group ',group)

       (defcustom ,im-sym
         ,im
         ,(concat "Modules to include for " lang ".\n"
                  "See `rhombulary-included-modules'.")
         :type '(repeat string)
         :group ',group)

       (defcustom ,em-sym
         ,em
         ,(concat "Modules to exclude for " lang ".\n"
                  "See `rhombulary-excluded-modules'.")
         :type '(repeat string)
         :group ',group)

       (defcustom ,raim-sym
         ,raim
         ,(concat "Whether include only ranked modules for " lang ".\n"
                  "That is in addition to any `rhombulary-included-modules'.\n"
                  "See `rhombulary-ranked-as-included-modules'.")
         :type 'boolean
         :group ',group)

       (defcustom ,aw-sym
         ,aw
         ,(concat "Additional words to include for " lang ".\n"
                  "See `rhombulary-additional-words'.")
         :type '(repeat (list (string :tag "Word")
                              (string :tag "From")
                              (string :tag "Help")))
         :group ',group)

       (defun ,(intern (concat "rhombulary-config-apply/" name)) ()
         ,(concat "Configure Rhombulary generator for " lang ".")
         (setq
          rhombulary-configuration-name ,name
          rhombulary-ranked-language-families ,rlf-sym
          rhombulary-ranked-modules ,rm-sym
          rhombulary-included-modules ,im-sym
          rhombulary-excluded-modules ,em-sym
          rhombulary-ranked-as-included-modules ,raim-sym
          rhombulary-additional-words ,aw-sym)))))

(defconst rhombulary-ranked-modules/racket/default
  '("'#%kernel"

    "racket/base"
    "racket"

    "syntax"

    "compiler"
    "launcher"
    "setup"

    "data/order"
    "data"

    "file"

    "math"

    "parser-tools"

    "pict"

    "scribble"

    "net"

    "db"

    "version"

    "json"
    "xml"
    "html"
    "wxme"

    "framework"
    "mred"
    "mrlib"
    "embedded-gui"
    "syntax-color"

    "drracket"
    "browser"

    "web-server"

    "errortrace"

    "rackunit"

    "pkg"

    "unstable/error"

    "redex"

    "srfi"

    "plot"

    "lazy")
  "Default Racket language module ranking.
See `rhombulary-ranked-modules'.")

(defconst rhombulary-excluded-modules/racket/default
  '(
    "2htdp"
    "deinprogramm"
    "games"
    "htdp"
    "lang/htdp-*"
    "lang/imageeq"
    "lang/posn"
    "lang/plt-pretty-big"
    "lang/plt-pretty-big-text"
    "lang/prim"
    "picturing-programs"
    "plai"
    "planet"
    "teachpack"
    "test-engine"
    "typed-racket"
    )
  "Default Racket modules to exclude.
See `rhombulary-excluded-modules'.")

(defconst rhombulary-additional-words/racket/default
  '(
    ;;; directives
    ("#lang" "reader" "directive")
    ("#reader" "reader" "directive")

    ;;; literal prefixes
    ("#hash" "reader" "literal\nhash table with equal? keys")
    ("#hashalw" "reader" "literal\nhash table with equal-always? keys")
    ("#hasheq" "reader" "literal\nhash table with eq? keys")
    ("#hasheqv" "reader" "literal\nhash table with eqv? keys")
    ("#rx" "reader" "literal\nregular expression of regexp kind")
    ("#px" "reader" "literal\nregular expression of pregexp kind")

    ;;; meta-languages
    ("at-exp" "at-exp" "meta-language")
    ("s-exp" "s-exp" "meta-language")

    ;;; syntax-parse keywords
    ("#:context" "syntax-parse" "keyword")
    ("#:literals" "syntax-parse" "keyword")
    ("#:datum-literals" "syntax-parse" "keyword")
    ("#:literal-sets" "syntax-parse" "keyword")
    ("#:track-literals" "syntax-parse" "keyword")
    ("#:conventions" "syntax-parse" "keyword")
    ("#:local-conventions" "syntax-parse" "keyword")
    ("#:disable-colon-notation" "syntax-parse" "keyword")
    ("#:at" "syntax-parse" "keyword")
    ("#:phase" "syntax-parse" "keyword")

    ;;; for form keywords
    ("#:when" "for" "keyword")
    ("#:unless" "for" "keyword")
    ("#:do" "for" "keyword")
    ("#:splice" "for" "keyword")
    ("#:break" "for" "keyword")
    ("#:final" "for" "keyword")
    ("#:length" "for/vector" "keyword")
    ("#:fill" "for/vector" "keyword")
    ("#:result" "for/foldr" "keyword")
    ("#:delay" "for/foldr" "keyword")
    ("#:delay-as" "for/foldr" "keyword")
    ("#:delay-with" "for/foldr" "keyword")

    ;;; output and input file access keywords
    ("#:mode" "open-output-file" "keyword")
    ("#:exists" "open-output-file" "keyword")
    ("#:permissions" "open-output-file" "keyword")
    ("#:replace-permissions?" "open-output-file" "keyword")

    ;;; struct form keywords
    ("#:mutable" "struct" "keyword")
    ("#:super" "struct" "keyword")
    ("#:inspector" "struct" "keyword")
    ("#:auto-value" "struct" "keyword")
    ("#:guard" "struct" "keyword")
    ("#:property" "struct" "keyword")
    ("#:transparent" "struct" "keyword")
    ("#:prefab" "struct" "keyword")
    ("#:sealed" "struct" "keyword")
    ("#:authentic" "struct" "keyword")
    ("#:name" "struct" "keyword")
    ("#:extra-name" "struct" "keyword")
    ("#:constructor-name" "struct" "keyword")
    ("#:extra-constructor-name" "struct" "keyword")
    ("#:reflection-name" "struct" "keyword")
    ("#:methods" "struct" "keyword")
    ("#:omit-define-syntaxes" "struct" "keyword")
    ("#:omit-define-values" "struct" "keyword")
    ("#:auto" "struct" "keyword")

    ;;; Scribble keywords
    ("#:tag" "Scribble" "keyword")
    ("#:tag-prefix" "Scribble" "keyword")
    ("#:style" "Scribble" "keyword")
    ("#:version" "Scribble" "keyword")
    ("#:date" "Scribble" "keyword")
    ("#:obfuscate?" "Scribble" "keyword")
    ("#:left?" "Scribble" "keyword")
    ("#:sep" "Scribble" "keyword")
    ("#:column-properties" "Scribble" "keyword")
    ("#:row-properties" "Scribble" "keyword")
    ("#:cell-properties" "Scribble" "keyword")
    ("#:sep-properties" "Scribble" "keyword")
    ("#:indent" "Scribble" "keyword")
    ("#:scale" "Scribble" "keyword")
    ("#:suffixes" "Scribble" "keyword")
    ("#:doc" "Scribble" "keyword")
    ("#:tag-prefixes" "Scribble" "keyword")
    ("#:underline?" "Scribble" "keyword")
    ("#:link-render-style" "Scribble" "keyword")
    ("#:indirect?" "Scribble" "keyword")
    ("#:extras" "Scribble" "keyword")

    ;;; comment keywords
    ("DEPRECATED" "convention" "comment keyword")
    ("FIXME" "convention" "comment keyword")
    ("TODO" "convention" "comment keyword")
    )
  "Default additional Racket words for content assist.
See `rhombulary-additional-words'.")

(defconst rhombulary-additional-words/zuo/default
  '(
    ;;; directives
    ("#lang" "reader" "directive")
    ;;; comment keywords
    ("DEPRECATED" "convention" "comment keyword")
    ("FIXME" "convention" "comment keyword")
    ("TODO" "convention" "comment keyword")
    )
  "Default additional Zuo words for content assist.
See `rhombulary-additional-words'.")

(rhombulary-define-config
 "Racket"
 '("Racket" "*" "HtDP" "Rhombus" "Zuo") ;; rhombulary-ranked-language-families
 rhombulary-ranked-modules/racket/default ;; rhombulary-ranked-modules
 nil ;; rhombulary-included-modules
 rhombulary-excluded-modules/racket/default ;; rhombulary-excluded-modules
 nil ;; rhombulary-ranked-as-included-modules
 rhombulary-additional-words/racket/default ;; rhombulary-additional-words
 )

(rhombulary-define-config
 "Zuo"
 '("Zuo") ;; rhombulary-ranked-language-families
 '("zuo-doc/fake-kernel" "zuo-doc/fake-zuo" "zuo-doc/fake-zuo-hygienic" "zuo-doc" "zuo" "**/zuo") ;; rhombulary-ranked-modules
 '("zuo-doc" "zuo" "**/zuo") ;; rhombulary-included-modules
 nil ;; rhombulary-excluded-modules
 t ;; rhombulary-ranked-as-included-modules
 rhombulary-additional-words/zuo/default ;; rhombulary-additional-words
 )

(rhombulary-define-config
 "Rhombus"
 '("Rhombus" "Racket" "*") ;; rhombulary-ranked-language-families
 '("rhombus" "shrubbery" "enforest" "pict" "draw" "scribble" "slideshow" "gui") ;; rhombulary-ranked-modules
 nil ;; rhombulary-included-modules
 nil ;; rhombulary-excluded-modules
 nil ;; rhombulary-ranked-as-included-modules
 rhombulary-additional-words/zuo/default ;; rhombulary-additional-words
 )

;;;###autoload
(defun rhombulary-configure/racket ()
  "Configure Rhombulary for Racket."
  (rhombulary-config-apply/racket)
  (rhombulary-set-language-family "Racket"))

;;;###autoload
(defun rhombulary-configure/zuo ()
  "Configure Rhombulary for Zuo."
  (rhombulary-config-apply/zuo)
  (rhombulary-set-language-family "Zuo"))

;;;###autoload
(defun rhombulary-configure/rhombus ()
  "Configure Rhombulary for Rhombus."
  (rhombulary-config-apply/rhombus)
  (rhombulary-set-language-family "Rhombus" "rhombus"))

(provide 'rhombulary-config)

;;; rhombulary-config.el ends here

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
