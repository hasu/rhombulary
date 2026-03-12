#lang racket/base

#|

Racket to Emacs Lisp syntax conversion.

|#

(provide symbol->elisp string->elisp)

(define (char-code->string num)
  (string (integer->char num)))

;; Characters not needing escaping in Emacs Lisp character, symbol, or string syntax.
(define (safe-ascii-code->string num)
  (cond
    ((= num 33) "!")
    ((= num 36) "$")
    ((= num 37) "%")
    ((= num 38) "&")
    ((= num 42) "*")
    ((= num 43) "+")
    ((= num 45) "-")
    ((= num 47) "/")
    ((<= 48 num 57) ;; 0-9
     (char-code->string num))
    ((= num 58) ":")
    ((= num 60) "<")
    ((= num 61) "=")
    ((= num 62) ">")
    ((= num 63) "?")
    ((= num 64) "@")
    ((<= 65 num 90) ;; A-Z
     (char-code->string num))
    ((= num 91) "[")
    ((= num 93) "]")
    ((= num 94) "^")
    ((= num 95) "_")
    ((<= 97 num 122) ;; a-z
     (char-code->string num))
    ((= num 123) "{")
    ((= num 125) "}")
    ((= num 126) "~")
    (else #f)))

(define (shorthand-escaped-ascii-code->string num)
  (cond
    ((= num 7) "\\a")
    ((= num 8) "\\b")
    ((= num 9) "\\t")
    ((= num 10) "\\n")
    ((= num 11) "\\v")
    ((= num 12) "\\f")
    ((= num 13) "\\r")
    ((= num 27) "\\e")
    ((= num 127) "\\d")
    (else #f)))

(define (char->elisp ch)
  (define num (char->integer ch))
  (cond
    ((safe-ascii-code->string num)
     => (lambda (str) (string-append "?" str)))
    ((shorthand-escaped-ascii-code->string num)
     => (lambda (str) (string-append "?" str)))
    ((= num 32) "\\s")
    ((= num 34) "?\\\"")
    ((= num 35) "?\\#")
    ((= num 39) "?\\'")
    ((= num 40) "?\\(")
    ((= num 41) "?\\)")
    ((= num 44) "?\\,")
    ((= num 46) "?\\.")
    ((= num 59) "?\\;")
    ((= num 92) "?\\\\")
    ((= num 96) "?\\`")
    ((= num 124) "?\\|")
    ((> num 4194303)
     ;; Not an Emacs Lisp character.
     (format "~s" ch))
    (else
     ;; Print everything else as a number.
     ;; In Emacs Lisp, characters are just numbers.
     (number->string num))))

(define (string-pad s up-to-len pad-ch)
  (define len (string-length s))
  (if (>= len up-to-len)
      s
      (let ((n (- up-to-len len)))
        (string-append (make-string n pad-ch) s))))

(define (u-escape v)
  (string-append "\\u" (string-pad (format "~x" v) 4 #\0)))

(define (U-escape v)
  (string-append "\\U00" (string-pad (format "~x" v) 6 #\0)))

(define (string-char->elisp ch)
  (define num (char->integer ch))
  (cond
    ((shorthand-escaped-ascii-code->string num)
     => (lambda (str) str))
    ((= num 34) "\\\"")
    ((= num 92) "\\\\")
    ((<= num 127) (string ch))
    ((<= num #xffff)
     (u-escape num))
    ((<= num #x10ffff)
     ;; Maximum Unicode code point, so we cannot use Unicode escapes for anything larger.
     (U-escape num))
    ((<= num 4194303)
     ;; These codes are still allowed for characters in Emacs multibyte strings.
     (format "\\x~x\\ " num))
    (else
     ;; Not an Emacs Lisp character.
     (format "~s" ch))))

(define (string->elisp str)
  (string-append "\""
                 (apply string-append
                        (map string-char->elisp (string->list str)))
                 "\""))

(define (symbol-escape str)
  (regexp-replace*
   #rx"([^a-zA-Z0-9+=*/_~!@$%^&:<>{}?-])"
   str
   "\\\\\\1"))

(define (symbol->elisp sym)
  (define str (symbol->string sym))
  (cond
    ((string=? str "")
     ;; Special syntax for the empty symbol.
     "\\#\\#")
    ((regexp-match? #rx"^[0-9]" str)
     ;; Special escape for a digit as the first symbol character.
     (string-append "\\" (symbol-escape str)))
    (else
     (symbol-escape str))))

#|

Copyright (C) 2019 the authors.

Authors: Tero Hasu

Permission is hereby granted, free of charge, to any person obtaining
a copy of this software and associated documentation files (the
"Software"), to deal in the Software without restriction, including
without limitation the rights to use, copy, modify, merge, publish,
distribute, sublicense, and/or sell copies of the Software, and to
permit persons to whom the Software is furnished to do so, subject to
the following conditions:

The above copyright notice and this permission notice shall be
included in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

|#
