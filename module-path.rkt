#lang racket/base

#|
|#

(require racket/list racket/match
         "util.rkt")

(define* warn-about-unsupported? (make-parameter #f))

(define* (extract-sym+mod tag)
  (match tag
    [(list (and (or 'def 'form) kind) (list (? list? mod) (? symbol? sym)))
     (values sym mod)]
    [(list (and 'meth kind) (list (list (? list? mod) (? symbol? iface)) (? symbol? sym)))
     (values sym mod)]
    [(list (and 'constructor kind) (list (? list? mod) (? symbol? sym)))
     (values sym mod)]
    [(list (and 'sig-val kind) (list (? list? mod) (? symbol? iface) (? symbol? sym)))
     (values sym mod)]
    [(cons (or 'idx 'mod-path 'tech 'xrepl) _) ;; ignored
     (values #f #f)]
    [_ ;; unknown
     (when (warn-about-unsupported?)
       (warn 'extract-sym+mod "unrecognized tag: ~s" tag))
     (values #f #f)]))

(define (strip-extension s)
  (let ((r (regexp-match #rx"^(.*)[.][^./]+$" s)))
    (and r (second r))))

(define (strip-any-main s)
  (define r (regexp-match #rx"^(.*)/main$" s))
  (if r (second r) s))

(define (rkt-basename-no-main str)
  (or (and-let* [bn (strip-extension str)] (strip-any-main bn))
      str))

;; Extracts a string against which to match module path patterns.
;; Submodules are ignored for purposes of matching.
(define* (module-spec-match-string x)
  (match x
    [(list 'lib (? string? str))
     str]
    [(list 'quote (? symbol? sym))
     (string-append "'" (symbol->string sym))]
    ((list 'submod main-mod (? symbol?))
     (module-spec-match-string main-mod))))

(define* (module-spec-extract-string x)
  (match x
    [(list 'lib (? string? str))
     (rkt-basename-no-main str)]
    [(list 'quote (? symbol? sym))
     (string-append "'" (symbol->string sym))]
    ((list 'submod main-mod (? symbol? sym))
     (module-spec-extract-string main-mod))))

(define* (module-spec-description x)
  (match x
    [(list 'lib (? string? str))
     (rkt-basename-no-main str)]
    [(list 'quote (? symbol? sym))
     (string-append "'" (symbol->string sym))]
    ((list 'submod main-mod (? symbol? sym))
     (format "~a'~a"
             (module-spec-description main-mod)
             sym))))

(module* main #f
  (define fs (list module-spec-match-string
                   module-spec-extract-string
                   module-spec-description))

  (define (g mod)
    (writeln (cons mod (map (lambda (f) (f mod)) fs))))

  (for-each g '((lib "racket/base.rkt")
                (lib "racket/main.rkt")
                (lib "racket.rkt")
                (quote #%kernel)
                (submod (lib "racket/list.rkt") main))))

#|

Copyright (c) 2013-2025 University of Bergen and the authors

Authors: Tero Hasu

Permission is hereby granted, free of charge, to any person
obtaining a copy of this software and associated documentation files
(the "Software"), to deal in the Software without restriction,
including without limitation the rights to use, copy, modify, merge,
publish, distribute, sublicense, and/or sell copies of the Software,
and to permit persons to whom the Software is furnished to do so,
subject to the following conditions:

The above copyright notice and this permission notice shall be
included in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.

|#
