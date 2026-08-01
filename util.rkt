#lang racket/base

(provide (all-defined-out))

(require racket/contract/base
         racket/match
         (for-syntax racket/base syntax/define))

;;; 
;;; provide and require conveniences
;;; 

(define-syntax (define+provide stx)
  (syntax-case stx ()
    [(_ . rest)
     (begin
       (define-values (id rhs)
         (normalize-definition stx #'lambda #t #t))
       #`(begin
           (define #,id #,rhs)
           (provide #,id)))]))

(define-syntax-rule (require+provide mod-path ...)
  (begin
    (require mod-path ...)
    (provide (all-from-out mod-path ...))))

(define (dynamic-require-or-default mod provided dflt)
  (with-handlers ([exn:fail? (lambda (e) dflt)])
    (dynamic-require mod provided)))

(module+ test
  (require rackunit)
  (check-pred procedure? (dynamic-require-or-default 'rackunit 'check-pred #f))
  (check-false (dynamic-require-or-default 'rackunit-nxist 'check-pred #f))
  (check-false (dynamic-require-or-default 'rackunit 'check-pred-nxist #f))
  (check-match (dynamic-require-or-default 'setup/language-family 'get-language-families #f)
               (or (? procedure?) #f)))

;;; 
;;; binding conveniences
;;; 

(define-syntax and-let*
  (syntax-rules ()
    [(_ e)
     e]
    [(_ [x v] more ...)
     (let ((x v))
       (and x (and-let* more ...)))]))

;;; 
;;; list conveniences
;;; 

(define-syntax-rule (push! lst elt)
  (set! lst (cons elt lst)))

;;; 
;;; printing conveniences
;;; 

(define (warn who form . vs)
  (apply fprintf (current-error-port)
         (string-append "WARNING in ~a: " form "\n") who vs))

;;; 
;;; matching conveniences
;;; 

(define-syntax-rule (matches? e pat ...)
  (match e (pat #t) ... (_ #f)))

#|

Copyright 2009 Helsinki Institute for Information Technology (HIIT)
and the authors. All rights reserved.

Authors: Tero Hasu <tero.hasu@hut.fi>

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
