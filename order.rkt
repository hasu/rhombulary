#lang racket/base

(provide (all-defined-out))

(require racket/contract data/order)

(define string-order
  (order 'string-order string? string=? string<?))

(define reverse-number-order
  (order 'reverse-number-order number? = >))

(define (order-by-key name domain-contract get-key key-order)
  (define (comparator x y)
    (define key-comparator (order-comparator key-order))
    (key-comparator (get-key x) (get-key y)))
  (order name domain-contract comparator))

(define (comparator-compose comparator-x comparator-y)
  (lambda (a b)
    (define r (comparator-x a b))
    (if (eq? r '=)
        (comparator-y a b)
        r)))

(define (order-compose name order-x order-y)
  (define domain-contract
    (and/c (order-domain-contract order-x)
           (order-domain-contract order-y)))
  (define comparator
    (comparator-compose (order-comparator order-x)
                        (order-comparator order-y)))
  (order name domain-contract comparator))

#|

Copyright (C) 2025 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
