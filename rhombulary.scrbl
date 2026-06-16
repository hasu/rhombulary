#lang scribble/manual
@;+PRIMARY_ACTION: export-as-site-page-source :site "terohasu" :file "rhombulary-api-doc.scrbl"

@(module front-matter racket/base
  (provide (all-defined-out))
  (define data
    '((date "2026-03-12T17:40:34+01:00")
      (lastmod "2026-05-27T01:40:17+02:00")
      (title "Rhombulary Racket API")
      (url "/rhombulary/api-doc/")
      (layout "scribble-manual")
      (tags ("Emacs" "Racket" "Rhombulary" "Scribble")))))

@(require (for-label racket/base racket/contract rhombulary/rhombulary-api rhombulary/rhombulary-cli))

@title{Rhombulary}

@author[@hyperlink["https://tero.hasu.is/"]{Tero Hasu}]

@deftech{Rhombulary} is primarily an Emacs Lisp package, but it does contain and rely on Racket code for determining what scribblings have been installed as documentation for the Racket that is running the code, and then also for extracting parts of that documentation in a textual ``blue boxes'' style, and writing out that data as Lisp for use within Emacs.

@section{Command-Line Interface}

The @racketmodfont{rhombulary/rhombulary-cli} module does not expose any Racket API, but rather it implements a command-line interface for the dictionary generator tool. It gets installed as the @exec{rhombulary} program if the project is @exec{raco pkg install}ed, but doing that is entirely optional for the functioning of the Emacs package.

The @tt{rhombulary} Emacs Lisp feature runs the @filepath{rhombulary-cli.rkt} file directly, and it therefore does not rely on the @exec{rhombulary} program being installed. Furthermore the Emacs Lisp functionality only uses the @exec{--input-eval} option when it calls @filepath{rhombulary-cli.rkt}, with the other options existing for testing purposes only. In essence the Emacs Lisp feature just uses @filepath{rhombulary-cli.rkt} for evaluating its instructions against the @racketmodname[rhombulary/rhombulary-api] interface, and it expresses those instructions in Racket rather than encoding them as command-line arguments.

The path of the @exec{racket} executable that is used for running @filepath{rhombulary-cli.rkt} from Emacs Lisp is determined by the @tt{rhombulary-racket-program} variable of the @tt{rhombulary} feature, which can be configured using the standard Emacs customization facility if the default setting does not correctly point to the desired Racket installation's @exec{racket}.

@section{Application Programming Interface}

@defmodule[rhombulary/rhombulary-api]

The dictionary generation API consists of a number of parameters for configuring the generator and functions for running the generator to emit Emacs Lisp code.

@(define-syntax-rule
  (defparam+emacs id more ...)
  (defparam id more ...
   " This parameter corresponds to the customizable Emacs variable " (tt (format "rhombulary-~a" 'id)) "."))

@defparam+emacs[configuration-name name string? #:value "generic"]{
A parameter that names the current generator configuration. Used in the naming of generated constants so that different name tables get different definitions.
}

@defparam+emacs[ranked-language-families lst (listof string?) #:value '("*")]{
A parameter of specifying language families in decreasing order of priority when ranking directionary entries. As a special case the string @racket["*"] matches any language family name. Dictionary entries are generated only for words of the specified language families.
}

@defparam+emacs[ranked-modules lst (listof string?) #:value null]{
A parameter of module path prefix patterns to rank documentation for an identifier so that the most frequently referenced definition would come first.
}

@defparam+emacs[included-modules lst (listof string?) #:value null]{
A parameter of module path prefix patterns for choosing the definitions to be included in the generated dictionary. This can be useful if one for example wants to have a dictionary for looking up Zuo definitions only, which are far fewer than those of Racket proper.
}

@defparam+emacs[excluded-modules lst (listof string?) #:value null]{
A parameter of module path prefix patterns for choosing the definitions to be excluded from the generated dictionary.
}

@defparam+emacs[ranked-as-included-modules flag boolean? #:value #f]{
A parameter indicating whether @racket[ranked-modules] should also be @racket[included-modules]. If this flag is true then only definitions from @racket[ranked-modules] and any @racket[included-modules] will be included in the generated dictionary.
}

@defparam+emacs[additional-words lst (listof (list/c string? string? string?)) #:value null]{
A parameter listing additional entries to include in the generator dictionary for words that are not otherwise documented. Each entry is represented as a tuple of three strings: (1) the word itself, (2) a description of its origin (e.g., a module path), and (3) a help text. The first line of the help text is the most significant, and some common strings for that line are "procedure" and "syntax".
}

@defparam[feature-name name string? #:value #f]{
A parameter for specifying the name of the Emacs Lisp feature name. There is no corresponding parameter on the Emacs Lisp side, and the value need not be specified. By default the feature name is derived from the path argument of any call to @racket[write-elisp-tables-to-file], and for @racket[display-elisp-tables] no feature name is set by default.
}

@defparam[provide-feature? flag boolean? #:value #f]{
A parameter for choosing whether to include a @tt{provide} form for the generated Emacs Lisp feature (see @racket[feature-name]). There is no corresponding parameter on the Emacs side, and the feature is generally not @tt{provide}d from the Lisp source files that Rhombulary generates and uses.
}

@defproc[(display-elisp-tables [out output-port? (current-output-port)]) any]{
Runs the generator to emit Emacs Lisp to the specified output port.
}

@defproc[(write-elisp-tables-to-file [path path-string?]) any]{
Runs the generator to emit Emacs Lisp into a file of the specified @racket[path].
}
