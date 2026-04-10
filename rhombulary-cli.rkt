#lang racket/base

#|

A convenience module for making calls to the Rhombulary Racket API.

For example:

racket rhombulary-cli.rkt -i << EOF
  (included-modules '("racket/function"))
  (additional-words '(("#lang" "reader" "directive")))
  (display-elisp-tables)
EOF

|#

(require racket/runtime-path
         "rhombulary-api.rkt")

(define-runtime-path api-rkt "rhombulary-api.rkt")
(define-runtime-path config-rkt "default-config.rkt")

(define (eval-from-stdin)
  (let ((in (current-input-port))
        (src-ns (current-namespace))
        (ns (make-base-empty-namespace))
        (api-mp (make-resolved-module-path api-rkt)))
    (namespace-require '(only racket/base #%app #%datum quote list) ns)
    ;; We attach the existing API module instantiation in order to
    ;; keep any modified parameters intact.
    (namespace-attach-module src-ns api-mp ns)
    (namespace-require api-mp ns)
    (let loop ()
      (define x (read in)) ;; assumes UTF-8 encoding (see read-char)
      (unless (eof-object? x)
        (eval x ns)
        (loop)))))

(module+ main
  (require racket/cmdline)

  (define out-file #f)
  (define eval? #f)

  (command-line
   #:once-each
   [("-c" "--config")
    name
    "use specified <name> in naming generated Lisp constants"
    (configuration-name name)]
   [("-d" "--default")
    "use default generator configuration for Racket"
    (map
     (lambda (set-option value)
       (set-option value))
     (list configuration-name ranked-language-families ranked-modules included-modules
           excluded-modules ranked-as-included-modules additional-words)
     (dynamic-require config-rkt 'the-default-config))]
   [("-f" "--file")
    output_file
    "write Emacs Lisp to the specified <output_file>"
    (set! out-file output_file)]
   [("-i" "--input-eval")
    "make API calls as specified via standard input"
    (set! eval? #t)]
   [("-n" "--feature")
    name
    "use specified Lisp base or feature <name>"
    (feature-name name)]
   [("-p" "--provide")
    "emit Emacs Lisp (provide '<feature>)"
    (provide-feature? #t)]
   #:args () (void))

  (cond
    [eval?
     (eval-from-stdin)]
    [out-file
     (write-elisp-tables-to-file out-file)]
    [else
     (display-elisp-tables)]))

#|

Copyright (C) 2025 Tero Hasu
Distributed under the MIT license.
See the file "LICENSE-MIT.txt" for the full license text.

|#
