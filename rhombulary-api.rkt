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
         ranked-modules included-modules excluded-modules
         excluded-module-words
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
(define ranked-modules (make-parameter null))
(define included-modules (make-parameter null))
(define excluded-modules (make-parameter null))
(define excluded-module-words (make-parameter null))
(define additional-words (make-parameter null))
(define feature-name (make-parameter #f))
(define provide-feature? (make-parameter #f))

(define (get-language-families-or-none)
  (define ((fail-thunk)) null)
  (define get
    (with-handlers ([exn:fail? fail-thunk])
      (dynamic-require 'setup/language-family 'get-language-families fail-thunk)))
  (get))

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

(define (make-module-pat-re pat)
  (if (string-prefix? pat "'")
      (string-append (regexp-quote-expand-wildcards pat) "$")
      (string-append (regexp-quote-expand-wildcards pat) "[./]")))

;; Returns #f if the argument list is empty, or a regexp otherwise.
(define (make-multi-module-pat-re lst)
  (and (not (null? lst))
       (regexp
        (string-append
         "^(?:"
         (string-join
          (map make-module-pat-re lst)
          "|")
         ")"))))

(define (make-module-rank)
  (define included-modules+rank
    (let ()
      (define len-prefixed
        (for/list ((str (in-list (reverse (ranked-modules))))
                   (i (in-naturals 1)))
          (list (string-length str) str i)))

      (define elt-order
        (order-compose
         'descending-str-len-order
         (order-by-key 'len-order list? first reverse-number-order)
         (order-by-key 'str-order list? second string-order)))

      (define less-than? (order-<? elt-order))

      (map
       (lambda (x)
         (match-define (list _ pat rank) x)
         (define re (regexp (string-append "^" (make-module-pat-re pat))))
         (cons re rank))
       (sort len-prefixed less-than?))))

  (define (module-rank mod-match-str)
    (or
     (ormap
      (lambda (re+rank)
        (match-define (cons re rank) re+rank)
        (and (regexp-match? re mod-match-str) rank))
      included-modules+rank)
     0))

  module-rank)

(define (make-exclude-module?)
  (define included-modules-re
    (make-multi-module-pat-re (included-modules)))

  (define excluded-modules-re
    (make-multi-module-pat-re (excluded-modules)))

  (define exclude-module?
    (if (not (or included-modules-re excluded-modules-re))
        (lambda (_) #f)
        (lambda (mod-match-str)
          (or (and included-modules-re
                   (not (regexp-match? included-modules-re mod-match-str)))
              (and excluded-modules-re
                   (regexp-match? excluded-modules-re mod-match-str))))))

  exclude-module?)

(define (compute-ranked-dentries dentries)
  (define exclude-module? (make-exclude-module?))
  (define module-rank (make-module-rank))

  (define grouped-dentries (make-hash)) ;; (hash/c string? (listof (cons/c exact-nonnegative-integer? dentry?)))

  (define (add-dentry! word entry)
    (define (update lst)
      (cons entry lst))
    (hash-update! grouped-dentries word update null))

  (for ([entry (in-stream dentries)])
    (define mod-match-str (dentry-mod-match-str entry))
    (when (and mod-match-str (not (exclude-module? mod-match-str)))
      (define rank (module-rank mod-match-str))
      (set-dentry-rank! entry rank)
      (define word (dentry-comp-word entry))
      (define tag (dentry-tag entry))
      (add-dentry! word entry)))

  (define dentry<?
    (let ()
      (define dentry-order
        (order-compose
         'descending-dentry-order
         (order-by-key 'rank-order dentry? dentry-rank reverse-number-order)
         (order-by-key 'tag-order dentry? dentry-tag datum-order)))
      (order-<? dentry-order)))

  (for/hash ([(word ranked-lst) grouped-dentries])
    (define lst (sort ranked-lst dentry<?))
    (values word lst)))

(define (display-elisp-tables [out (current-output-port)])
  (define xref (load-collections-xref))
  (define files->tag->offset (fetch-files->tag->offset))

  (define ranked-dentries (compute-ranked-dentries (dentry-stream xref)))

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
                   (assignment ranked-modules)
                   (assignment included-modules)
                   (assignment excluded-modules)
                   (assignment excluded-module-words)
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
  (define (tag->mod+path+anchor tag)
    (define-values (path anchor)
      (xref-tag->path+anchor xref tag))
    (if (not path)
        (warn 'tag->mod+path+anchor "could not resolve tag: ~s" tag)
        (let ()
          (define-values (sym mod) (extract-sym+mod tag))
          (define mod-str (module-spec-description mod))
          (list mod-str path anchor))))

  (let ()
    (define sorted
      ;; (listof (cons/c string? (listof dentry?)))
      ;; sorted by word, and dentries by rank
      (let ((lst (for/list (((word dentries) ranked-dentries))
                   (cons word dentries))))
        (sort lst string<? #:key car)))
    (fprintf out "\n(defconst rhombulary-~a-url-lookup-table '(\n" config)
    (for ((word+lst (in-list sorted)))
      (match-define (cons str dentries) word+lst)
      (define mod+path+anchor-lst
        (for/list ([entry (in-list dentries)]
                   #:do [(define mod+path+anchor (tag->mod+path+anchor (dentry-tag entry)))]
                   #:when mod+path+anchor)
          mod+path+anchor))
      (unless (empty? mod+path+anchor-lst)
        (fprintf out "(~a" (string->elisp str))
        (for ([mod+path+anchor (in-list mod+path+anchor-lst)])
          (match-define (list mod-str path anchor) mod+path+anchor)
          (fprintf out " (~a ~a ~a)"
                   (string->elisp mod-str)
                   (string->elisp (path->string path))
                   (if anchor (string->elisp anchor) "nil")))
        (fprintf out ")\n")))
    (fprintf out ")) ;; end rhombulary-~a-url-lookup-table\n" config))

  (define exclude-module-word?
    (let ((re (make-multi-module-pat-re (excluded-module-words))))
      (if (not re)
          (lambda (_) #f)
          (lambda (mod-str)
            (regexp-match? re mod-str)))))

  (define mod-str-set (mutable-set))

  (define (add-mod-str! mod)
    (unless (exclude-module-word? (module-spec-match-string mod))
      (set-add! mod-str-set (module-spec-extract-string mod))))

  ;; Add some known modules that may not otherwise appear.
  (for ((mod '((lib "racket/base.rkt"))))
    (add-mod-str! mod))

  (define (get-mod+bluebox dentry)
    (define mod (dentry-mod dentry))
    (add-mod-str! mod)
    (define bluebox-str (dentry-blueboxes-string dentry files->tag->offset))
    (define mod-desc (module-spec-description mod))
    (list mod-desc bluebox-str))

  (let ((h (make-hash)))
    ;; Fetch bluebox strings, for each module.
    (for (((word dentries) ranked-dentries))
      (hash-set! h word (map get-mod+bluebox dentries)))

    ;; Add module names also as words if not otherwise present in the
    ;; documentation index so that completion at least will work for
    ;; those names when typing in `require` forms.
    (for ((str (in-set mod-str-set)))
      (define (updater lst)
        (or lst `((,str "module"))))
      (hash-update! h str updater #f))

    ;; Add any specifically requested additional words also. Add them
    ;; with the highest priority.
    (for ((triple (in-list (additional-words))))
      (match-define (list word mod help) triple)
      (define (updater lst)
        (cons (list mod help) lst))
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
      (for ((mod+bluebox (in-list lst)))
        (match-define (list mod-str bluebox-str) mod+bluebox)
        (fprintf out " (~a ~a)"
                 (string->elisp mod-str)
                 (string->elisp (or bluebox-str mod-str))))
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

Copyright (C) 2025 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
