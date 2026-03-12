#lang info
(define name "Rhombulary")
(define blurb
  '("Scribble-documented API name lookup for Emacs"
    " based on ahead-of-time generated global symbol tables"))
(define scribblings '(("rhombulary.scrbl" ())))
(define deps '(("base" #:version "8.4.0.2")
               "data-lib" "racket-index" "scribble-lib"))
(define build-deps '("racket-doc"))
(define racket-launcher-libraries
  '("rhombulary-cli.rkt"))
(define racket-launcher-names
  '("rhombulary"))
