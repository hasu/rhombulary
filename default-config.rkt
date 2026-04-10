#lang racket/base

#|

Defines the CLI --default configuration only, which can be useful for
testing the CLI tool directly.

|#

(provide the-default-config)

;; We use strings to allow for configuration in Emacs Lisp. Listed in
;; order of highest rank first. Anything not listed will have the
;; lowest rank of 0.
(define default-ranked-modules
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

    "lazy"))

;; Also for excludes we use strings to allow for straightforward
;; configuration in Emacs Lisp. If an entry starts with a single quote
;; it must match exactly. Otherwise the string is assumed to be a
;; prefix, which in order to match is to be immediately followed by
;; either a period or a slash. Only shortest prefixes should be
;; included in the list as anything else is redundant and will lead to
;; unnecessary inefficiency.
(define default-excluded-modules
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
    ))

(define the-default-config
  `("racket" ;; configuration-name
    ("Racket" "*" "HtDP") ;; ranked-language-families
    ,default-ranked-modules ;; ranked-modules
    () ;; included-modules
    ,default-excluded-modules ;; excluded-modules
    #f ;; ranked-as-included-modules
    () ;; additional-words
    ))
