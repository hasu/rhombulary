#lang racket/base

(require racket/contract
         racket/format
         racket/match
         racket/pretty
         racket/stream
         racket/string
         scribble/core
         scribble/xref
         scribble/manual-struct
         setup/xref
         "module-path.rkt"
         "racket-blueboxes.rkt"
         "stream.rkt"
         "tag.rkt"
         "util.rkt")

(provide (contract-out
          [dentry? (-> any/c boolean?)]
          [dentry-disp-word (-> dentry? string?)] ;; for display
          [dentry-comp-word (-> dentry? string?)] ;; for completion
          [dentry-tag (-> dentry? tag?)]
          [dentry-mod (-> dentry? (or/c list? false/c))]
          [dentry-mod-path? (-> dentry? boolean?)]
          [dentry-mod-match-str (-> dentry? (or/c string? false/c))] ;; for matching
          [dentry-from-doc (-> dentry? string?)]
          [dentry-from-libs (-> dentry? (or/c string? false/c))]
          [dentry-kind (-> dentry? (or/c string? false/c))]
          [dentry-language-families (-> dentry? (listof string?))]
          [dentry-rank (-> dentry? (or/c exact-integer? false/c))]
          [set-dentry-rank! (-> dentry? exact-integer? any)]
          [dentry-blueboxes-string (-> dentry? list? (or/c string? false/c))]
          [dentry-path+anchor (-> dentry? xref? (values (or/c path? false/c) (or/c string? false/c)))]
          [dentry-stream (-> xref? stream?)]
          ))

;; Dictionary entry.
(struct dentry (
                disp-word ;; string?, for display
                comp-word ;; string?, for completion
                tag ;; sexp
                mod ;; (or/c sexp false/c)
                mod-match-str ;; (or/c string? false/c)
                from-doc ;; string?
                from-libs ;; (or/c string? false/c)
                kind ;; (or/c string? false/c)
                module-kind ;; (or/c symbol? false/c)
                language-families ;; (listof string?)
                [rank #:mutable] ;; (or/c exact-integer? false/c)
                ) #:transparent)

(define (bluebox->string strs)
  (string-join
   (map (lambda (str) (regexp-replace* #rx"\u00a0" str " "))
        strs)
   "\n"))

;; Some definitions (e.g., those in srfi/13) have documentation, but
;; no blueboxes data, and #f is returned in such cases.
(define (dentry-blueboxes-string dentry files->tag->offset)
  (define tag (dentry-tag dentry))
  (define strs (fetch-strs-for-single-tag files->tag->offset tag))
  (and strs (bluebox->string strs)))

(define (path+anchor->file-url path anchor)
  (string-append
   "file://"
   (path->string path)
   (if anchor (string-append "#" anchor) "")))

(define (dentry-path+anchor dentry xref)
  (define tag (dentry-tag dentry))
  (xref-tag->path+anchor xref tag))

(define (dentry-file-url dentry xref)
  (define-values (path anchor) (dentry-path+anchor dentry xref))
  (and path (path+anchor->file-url path anchor)))

(define (dentry-mod-path? dentry)
  (and (dentry-module-kind dentry) #t))

(define-values (dyn-exported-index-desc*? dyn-exported-index-desc*-extras)
  (let ((p? (dynamic-require-or-default 'scribble/manual-struct 'exported-index-desc*? #f))
        (default-get-extras (lambda (_) #hasheq())))
    (if p?
        (values p? (dynamic-require-or-default 'scribble/manual-struct 
                                               'exported-index-desc*-extras
                                               default-get-extras))
        (values (lambda (_) #f) default-get-extras))))

(define-values (dyn-index-desc? dyn-index-desc-extras)
  (let ((p? (dynamic-require-or-default 'scribble/manual-struct 'index-desc? #f))
        (default-get-extras (lambda (_) #hasheq())))
    (if p?
        (values p? (dynamic-require-or-default 'scribble/manual-struct 
                                               'index-desc-extras
                                               default-get-extras))
        (values (lambda (_) #f) default-get-extras))))

;; desc is (or/c index-desc? exported-index-desc? exported-index-desc*? any/c)
(define (entry-desc-extras desc) ;; (-> any/c desc-extras/c)
  (cond
    ((dyn-exported-index-desc*? desc) (dyn-exported-index-desc*-extras desc))
    ((dyn-index-desc? desc) (dyn-index-desc-extras desc))
    (else #hasheq())))

(define (extras-language-families extras)
  (hash-ref extras 'language-family '("Racket")))

(define (dentry-stream xref)
  (define (do-entry return entry)
    (define desc (entry-desc entry))
    (define extras (entry-desc-extras desc))
    (unless (or (hash-ref extras 'hidden? #f) (hash-ref extras 'part? #f))
      (define words (entry-words entry))
      (when (null? (cdr words))
        (define word (car words))
        (define tag (entry-tag entry))
        (define-values (sym mod) (extract-sym+mod tag))
        (define mod-match-str (and mod (module-spec-match-string mod)))
        (define module-kind (hash-ref extras 'module-kind #f))
        (unless (regexp-match? #px"\\s" word)
          (define comp-word
            (if (and sym (regexp-match-exact? #px"\\(.+\\)" word))
                (symbol->string sym)
                word))
          (define kind (or (hash-ref extras 'kind #f)
                           (and module-kind (format "~a module" module-kind))))
          (define fams (extras-language-families extras))
          (define from-doc (tag-description tag))
          (define from-libs
            (let ([strs (or (and-let* [libs (hash-ref extras 'display-from-libs #f)]
                              (map content->string libs))
                            (and (exported-index-desc? desc)
                                 (map ~s (exported-index-desc-from-libs desc))))])
              (and (pair? strs) (string-join strs ", "))))
          (return (dentry word comp-word tag mod mod-match-str from-doc from-libs kind module-kind fams #f))))))

  (stream-returning do-entry (in-list (xref-index xref))))

(module+ test
  (require rackunit)
  (define xref (load-collections-xref))
  (for ((entry (in-list (xref-index xref))))
    (define tag (entry-tag entry))
    (check-not-exn (lambda () (tag-description tag)))

    (define-values (sym mod) (extract-sym+mod tag))
    (when mod
      (check-not-exn (lambda () (module-spec-match-string mod))))

    (define desc (entry-desc entry))
    (define extras (entry-desc-extras desc))
    (check-pred hash? extras)))

#|

Copyright (C) 2026 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
