#lang racket/base

#|

Functions for generating global Racket symbol lookup tables, expressed
in Emacs Lisp, for looking either documentation URLs or "blueboxes"
API documentation text.

The table for looking up documentation URLs naturally only includes
documented symbols, and not necessarily all of them, depending on what
is excluded. There may be multiple URLs per symbol, and it is up to
the client software whether to immediately choose the
first (supposedly "best") choice, as ordered by the exporting module's
ranking.

|#

(provide configuration-name
         ranked-language-families
         ranked-modules included-modules excluded-modules
         ranked-as-included-modules
         additional-words feature-name provide-feature?
         display-elisp-tables write-elisp-tables-to-file)

(require racket/file racket/function racket/list
         racket/match racket/path racket/pretty
         racket/set racket/stream racket/string racket/syntax
         data/order
         scribble/xref
         setup/dirs setup/xref
         "elisp.rkt" "module-path.rkt" "order.rkt"
         "racket-blueboxes.rkt" "util.rkt" "xref.rkt")

(define configuration-name (make-parameter "generic"))
(define ranked-language-families (make-parameter '("*")))
(define ranked-modules (make-parameter null))
(define included-modules (make-parameter null))
(define ranked-as-included-modules (make-parameter #f))
(define excluded-modules (make-parameter null))
(define additional-words (make-parameter null))
(define feature-name (make-parameter #f))
(define provide-feature? (make-parameter #f))

(define get-language-families-or-none
  (dynamic-require-or-default 'setup/language-family 'get-language-families (lambda () null)))

(module+ test
  (require rackunit)
  (check-pred list? (get-language-families-or-none)))

(define (get-fams-and-famroots)
  (for/hash ([ht (in-list (get-language-families-or-none))]
             #:do [(define family (hash-ref ht 'family #f))]
             #:when family)
    (values family (hash-ref ht 'family-root #f))))

;; Like regexp-quote, but supports wildcards * and **, where the
;; latter matches path separators, but the former does not.
(define (regexp-quote-expand-wildcards str)
  (regexp-replace*
   #rx"(?:\\*+|[^*]+)"
   str
   (lambda (x)
     (cond
       [(string=? x "*") "[^/]*"]
       [(string-prefix? x "*") ".*"]
       [else (regexp-quote x)]))))

(define ((make-module-pat-re rq) pat)
  (if (string-prefix? pat "'")
      (string-append (rq pat) "$")
      (string-append (rq pat) "(?:[./]|$)")))

(define (make-multi-module-pat-re wild-lst [lit-lst '()])
  (regexp
   (string-append
    "^(?:"
    (string-join
     (append
      (map (make-module-pat-re regexp-quote-expand-wildcards) wild-lst)
      (map (make-module-pat-re regexp-quote) lit-lst))
     "|")
    ")")))

(define (make-rank-module next-rank)
  (define modules-re+rank
    (let ()
      (define len-prefixed
        (for/list ((str (in-list (reverse (ranked-modules)))))
          (define rank (next-rank))
          (list (string-length str) str rank)))

      (define elt-order
        (order-compose
         'descending-str-len-order
         (order-by-key 'len-order list? first reverse-number-order)
         (order-by-key 'str-order list? second string-order)))

      (define less-than? (order-<? elt-order))

      (map
       (lambda (x)
         (match-define (list _ pat rank) x)
         (define re (regexp (string-append "^" ((make-module-pat-re regexp-quote) pat))))
         (cons re rank))
       (sort len-prefixed less-than?))))

  (define (module-rank mod-match-str)
    (or
     (ormap
      (lambda (re+rank)
        (match-define (cons re rank) re+rank)
        (and (regexp-match? re mod-match-str) rank))
      modules-re+rank)
     0))

  module-rank)

(define (make-exclude-module?)
  (define included-modules-re
    (let ((ims (included-modules))
          (ranked? (ranked-as-included-modules)))
      (and (or ranked? (not (null? ims)))
           (make-multi-module-pat-re ims (if ranked? (ranked-modules) null)))))

  (define excluded-modules-re
    (let ((ems (excluded-modules)))
      (and (not (null? ems))
           (make-multi-module-pat-re (excluded-modules)))))

  (define exclude-module?
    (if (not (or included-modules-re excluded-modules-re))
        (lambda (_) #f)
        (lambda (mod-match-str)
          (or (and included-modules-re
                   (not (regexp-match? included-modules-re mod-match-str)))
              (and excluded-modules-re
                   (regexp-match? excluded-modules-re mod-match-str))))))

  exclude-module?)

(define (make-rank-families next-rank)
  (define family-ranks null) ;; highest first
  (define other-family-rank #f)
  (for ((str (in-list (reverse (ranked-language-families)))))
    (define rank (next-rank))
    (if (string=? str "*")
        (set! other-family-rank rank)
        (push! family-ranks (cons str rank))))

  (define (rank-family family)
    (or (and-let* [entry (assoc family family-ranks)] (cdr entry))
        other-family-rank
        0))

  (lambda (families)
    (for/fold ((m 0)) ((family (in-list families)))
      (max m (rank-family family)))))

(define (compute-ranked-dentries dentries)
  (define-values (more-ranks? next-rank) (sequence-generate (in-naturals 1)))
  (define non-module-rank (next-rank))
  (define exclude-module? (make-exclude-module?)) ;; (-> string? boolean?)
  (define rank-module (make-rank-module next-rank)) ;; (-> string? exact-nonnegative-integer?)
  (define rank-families (make-rank-families next-rank)) ;; (-> (listof string?) exact-nonnegative-integer?)

  (define grouped-dentries (make-hash)) ;; (hash/c string? (listof (cons/c exact-integer? dentry?)))

  (define (add-dentry! word entry)
    (define (update lst)
      (cons entry lst))
    (hash-update! grouped-dentries word update null))

  (for ([dentry (in-stream dentries)])
    (define fams (dentry-language-families dentry))
    (define fam-rank (rank-families fams))
    (unless (= fam-rank 0)
      (define mod-match-str (dentry-mod-match-str dentry))
      (when (if mod-match-str
                (not (exclude-module? mod-match-str))
                (and (dentry-mod-path? dentry)
                     (not (exclude-module? (dentry-comp-word dentry)))))
        (define mod-rank (if mod-match-str (rank-module mod-match-str) non-module-rank))
        (define rank (+ fam-rank mod-rank))
        (set-dentry-rank! dentry rank)
        (define word (dentry-comp-word dentry))
        (add-dentry! word dentry))))

  (define dentry<?
    (let ()
      (define dentry-order
        (order-compose
         'descending-dentry-order
         (order-by-key 'rank-order dentry? dentry-rank reverse-number-order)
         (order-by-key 'tag-order dentry? dentry-tag datum-order)))
      (order-<? dentry-order)))

  (sort
   (for/list ([(word ranked-lst) (in-hash grouped-dentries)])
     (define lst (sort ranked-lst dentry<?))
     lst)
   string<?
   #:key (lambda (dentries) (dentry-comp-word (car dentries)))))

(define (display-elisp-tables [out (current-output-port)])
  (define xref (load-collections-xref))
  (define files->tag->offset (fetch-files->tag->offset))

  (define ranked-dentries (compute-ranked-dentries (dentry-stream xref))) ;; (listof (listof dentry?))

  ;; A directory that can be used to construct a document search URL
  ;; for a local Racket installation. Can be #f if not available.
  (define doc-dir (find-doc-dir))

  ;; A user-specific "doc" directory, which may or may not exist,
  ;; presumably depending on whether the user has installed any
  ;; packages.
  (define user-doc-dir (find-user-doc-dir))

  (define config (configuration-name))
  (define feature (feature-name))

  (when feature
    (fprintf out ";;; ~a.el --- Rhombulary name lookup data  -*- lexical-binding: t; -*-\n"
             feature))
  (fprintf out ";; generated -- do not edit\n")

  (let-syntax ([assignment (syntax-rules ()
                             [(_ var) (cons 'var (var))])])
    (fprintf out ";; configuration: ~s\n\n"
             (list (assignment configuration-name)
                   (assignment ranked-language-families)
                   (assignment ranked-modules)
                   (assignment included-modules)
                   (assignment excluded-modules)
                   (assignment ranked-as-included-modules)
                   (assignment additional-words))))

  (writeln `(defconst ,(format-symbol "rhombulary-~a-doc-dir" config)
              ,(if doc-dir (path->string doc-dir) 'nil)
              ,(string-join
                '("Racket installation's \"doc\" directory."
                  "Either a path string or nil for none.")
                "\n")) out)
  (writeln `(defconst ,(format-symbol "rhombulary-~a-user-doc-dir" config)
              ,(path->string user-doc-dir)
              ,(string-join
                '("User-specific Racket \"doc\" directory."
                  "The directory may or may not exist.")
                "\n"))
           out)

  (newline out)
  (writeln `(defconst ,(format-symbol "rhombulary-~a-language-families" config)
              ',(for/list ([(k v) (in-hash (get-fams-and-famroots))])
                  (list k (or v 'nil)))
              "Language families and family roots.")
           out)

  ;; Returns #f if resolution fails.
  (define (get-origin+path+anchor dentry)
    (define-values (path anchor)
      (dentry-path+anchor dentry xref))
    (if (not path)
        (warn 'get-origin+path+anchor "could not resolve tag: ~s" (dentry-tag dentry))
        (let ((from-doc (dentry-from-doc dentry)))
          (list from-doc path anchor))))

  (let ()
    (fprintf out "\n(defconst rhombulary-~a-url-lookup-table '(\n" config)
    (for ((dentries (in-list ranked-dentries)))
      (define origin+path+anchor-lst
        (for/list ([dentry (in-list dentries)]
                   #:do [(define origin+path+anchor (get-origin+path+anchor dentry))]
                   #:when origin+path+anchor)
          origin+path+anchor))
      (unless (empty? origin+path+anchor-lst)
        (fprintf out "(~a" (string->elisp (dentry-comp-word (car dentries))))
        (for ([origin+path+anchor (in-list origin+path+anchor-lst)])
          (match-define (list from-doc path anchor) origin+path+anchor)
          (fprintf out " (~a ~a ~a)"
                   (string->elisp from-doc)
                   (string->elisp (path->string path))
                   (if anchor (string->elisp anchor) "nil")))
        (fprintf out ")\n")))
    (fprintf out ")) ;; end rhombulary-~a-url-lookup-table\n" config))

  (define (get-origin+bluebox dentry)
    (define from-doc (dentry-from-doc dentry))
    (define bluebox-str
      (or (dentry-blueboxes-string dentry files->tag->offset)
          (let ((kind (dentry-kind dentry))
                (word (dentry-disp-word dentry)))
            (string-append (or kind "") "\n" word))))
    (define from-libs (dentry-from-libs dentry))
    (list from-doc bluebox-str from-libs))

  (let ((h (make-hash)))
    ;; Fetch bluebox strings, for each module.
    (for ((dentries (in-list ranked-dentries)))
      (define word (dentry-comp-word (car dentries)))
      (hash-set! h word (map get-origin+bluebox dentries)))

    ;; Add any specifically requested additional words also. Add them
    ;; with the highest priority.
    (for ((triple (in-list (additional-words))))
      (match-define (list word mod help) triple)
      (define (updater lst)
        (cons (list mod help #f) lst))
      (hash-update! h word updater null))

    ;; Sorted list, by word.
    (define sorted
      (sort
       (for/list (((word entries) (in-hash h)))
         (cons word entries))
       string<? #:key car))

    (fprintf out "\n(defconst rhombulary-~a-bluebox-lookup-table '(\n" config)
    (for ((entry (in-list sorted)))
      (match-define (cons word lst) entry)
      (fprintf out "(~a" (string->elisp word))
      (for ((origin+bluebox (in-list lst)))
        (match-define (list from-doc bluebox-str from-libs) origin+bluebox)
        (fprintf out " (~a ~a ~a)"
                 (string->elisp from-doc)
                 (string->elisp (or bluebox-str ""))
                 (if from-libs (string->elisp from-libs) "nil")))
      (fprintf out ")\n"))
    (fprintf out ")) ;; end rhombulary-~a-bluebox-lookup-table\n" config))

  (when feature
    (when (provide-feature?)
      (fprintf out "\n(provide '~a)\n" feature))
    (fprintf out "\n;;; ~a.el ends here\n" feature)))

(define (write-elisp-tables-to-file path)
  (parameterize ([feature-name
                  (or (feature-name)
                      (path-replace-extension
                       (file-name-from-path path)
                       #""))])
    (make-parent-directory* path)
    (call-with-output-file*
      path
      display-elisp-tables
      #:exists 'truncate/replace)))

(module+ main
  (require racket/cmdline)
  (command-line
   #:once-each
   [("-w" "--warn")
    "warn about more things"
    (warn-about-unsupported? #t)])
  (display-elisp-tables))

#|

Copyright (C) 2025-2026 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
