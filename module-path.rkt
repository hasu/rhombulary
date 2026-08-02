#lang racket/base

#|
|#

(require racket/list racket/match racket/string
         "util.rkt")

(define+provide warn-about-unsupported? (make-parameter #f))

(define+provide (extract-sym+mod tag)
  (match tag
    [(list (or 'def 'form) (list* (? list? mod) (? symbol? sym) _))
     (values sym mod)]
    [(list 'meth (list (list (? list? mod) (? symbol?)) (? symbol? sym)))
     (values sym mod)]
    [(list 'constructor (list (? list? mod) (? symbol? sym)))
     (values sym mod)]
    [(list 'sig-val (list (? list? mod) (? symbol?) (? symbol? sym)))
     (values sym mod)]
    [(cons (or 'idx 'mod-path 'tech 'xrepl) _) ;; ignored
     (values #f #f)]
    [_ ;; unknown
     (when (warn-about-unsupported?)
       (warn 'extract-sym+mod "unrecognized tag: ~s" tag))
     (values #f #f)]))

;; Extracts a list of strings from a module path for display and
;; matching.
(define+provide (module-spec-string-content mod)
  (define (id->string id)
    (string-append "'" (symbol->string id)))

  (define submod-path-element->string
    (match-lambda
      [(? symbol? id)
       (symbol->string id)]
      [(and ".." str)
       str]))

  (match mod
    [(list 'quote (? symbol? id))
     (list (id->string id))]
    [(? string? rel-string)
     (list rel-string)]
    [(list 'lib (? string? rel-string) ...)
     (reverse rel-string)]
    [(? symbol? id)
     (list (id->string id))]
    [(list 'file (? string? str))
     (list str)]
    [(list 'planet (? symbol? id))
     (list "planet" (id->string id))]
    [(list 'planet (? string? str))
     (list "planet" str)]
    [(list 'planet (? string? f) (list* (? string? user) (? string? pkg) _) (? string? p) ...)
     `("planet" ,user ,pkg ,@(reverse p) ,f)]
    [(list 'submod root sub-path ..1)
     (append (module-spec-string-content root)
             (map submod-path-element->string sub-path))]))

;; Extracts a string against which to match module path patterns.
;; Submodules are ignored for purposes of matching.
(define+provide module-spec-match-string
  (match-lambda
    ((list 'submod (and (not "." "..") root-mod) (? symbol?) ..1)
     (module-spec-match-string root-mod))
    (mod
     (string-join (module-spec-string-content mod) "/"))))

(module+ test
  (require rackunit)
  (for ((input/expected
         '(
           ((quote #%kernel) ("'#%kernel"))
           ((lib "racket/string.rkt") ("racket/string.rkt"))
           ((lib "rhombus/rx.rhm") ("rhombus/rx.rhm"))
           ((submod (lib "rhombus/private/amalgam.rkt") core)
            ("rhombus/private/amalgam.rkt" "core"))
           ((planet "html-parser.rkt" ("ashinn" "html-parser.plt" 1 2))
            ("planet" "ashinn" "html-parser.plt" "html-parser.rkt"))
           )))
    (define actual (module-spec-string-content (car input/expected)))
    (define expected (cadr input/expected))
    (check-equal? actual expected)))

#|

Copyright (c) 2013-2026 University of Bergen and the authors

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
