#lang info
(define name "Rhombulary")
(define blurb
  '("Rackety name completion in Emacs"
    " based on Scribbled API documentation"))
(define scribblings '(("rhombulary.scrbl" ())))
(define deps '(("base" #:version "8.4.0.2")
               "data-lib" "racket-index"
               ("scribble-lib" #:version "1.53")))
(define build-deps '("racket-doc"))
(define racket-launcher-libraries
  '("rhombulary-cli.rkt"))
(define racket-launcher-names
  '("rhombulary"))
