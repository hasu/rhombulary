#lang racket/base

(provide tag-description)

(require racket/format racket/match racket/string)

(define (mod-content mod)
  (match mod
    [(list 'lib (? string? str))
     (list str)]
    [(list 'quote (? symbol? sym))
     (list (string-append "'" (symbol->string sym)))]
    [(list 'submod parent (? symbol? sym))
     `(,@(mod-content parent) ,(symbol->string sym))]))

(define (qual-content qual)
  (match qual
    [(list (? symbol?) #f)
     null]
    [(list (? symbol?) (? symbol? space))
     (list (symbol->string space))]
    [_ (list (~a qual))]))

(define (tag-content tag)
  (match tag
    [(list (and 'def kind) (list (? list? mod) (? symbol?) qual))
     `(,@(mod-content mod) ,@(qual-content qual) ,(symbol->string kind))]
    [(list (and (or 'def 'form) kind) (cons (? list? mod) _))
     `(,@(mod-content mod) ,(symbol->string kind))]
    [(list (and 'meth kind) (list (list (? list? mod) (? symbol? cls)) (? symbol?)))
     `(,@(mod-content mod) ,(symbol->string cls) ,(symbol->string kind))]
    [(list (and 'constructor kind) (list (? list? mod) (? symbol?)))
     `(,@(mod-content mod) ,(symbol->string kind))]
    [(list (and 'sig-val kind) (list (? list? mod) (? symbol? sig) (? symbol?)))
     `(,@(mod-content mod) ,(symbol->string sig) ,(symbol->string kind))]
    [(list (and 'mod-path kind) (? string? str))
     (list str (symbol->string kind))]
    [(list (? symbol? kind) content)
     (list (~a content) (symbol->string kind))]))

;; Attempts to derive a reasonably unique yet reader friendly
;; documentation source qualifier for a word from its tag. May be used
;; for presenting in choice lists.
(define (tag-description tag)
  (string-join (tag-content tag)))

#|

Copyright (C) 2026 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
