#lang racket/base

(provide stream-returning)

(require racket/stream)

;; Constructs a stream of values as returned by the specified
;; `proc'edure when given values one at a time in order from the
;; specified `seq'uence.
(define (stream-returning proc seq)
  (define-values (next? next) (sequence-generate seq))
  (define prompt-tag (make-continuation-prompt-tag 'stream-returning))

  (define (return elt)
    (abort-current-continuation
     prompt-tag
     (lambda ()
       (stream-cons #:eager elt (do-seq)))))

  (define (do-seq)
    (if (not (next?))
        null
        (let ((elt (next)))
          (call-with-continuation-prompt
           (lambda ()
             (proc return elt)
             (stream-lazy (do-seq)))
           prompt-tag))))

  (do-seq))

#|

Copyright (C) 2026 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
