;; SPDX-FileCopyrightText: 2026 Artyom Bologov
;; SPDX-License-Identifier: MIT

;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use,
;;; copy, modify, merge, publish, distribute, sublicense, and/or
;;; sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following
;;; conditions:
;;;
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES
;;; OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR
;;; OTHER DEALINGS IN THE SOFTWARE.

(define-library (srfi 283)
  (export check-of procedure-checks-of
          type-of procedure-types-of
          type->check check->sexp type->sexp)
  (import (scheme base))
  (cond-expand
    (chibi
     (import (chibi ast))
     (include "chibi.scm"))
    (teeny
     (import (init))
     (include "teeny.scm"))
    ;; Portable version
    (else
     (begin
       (define (check-of datum)
         ;; Add environment? and parameter? whenever SRFI 282 is supported
         (cond
          ((eof-object? datum) eof-object?)
          ((string? datum) string?)
          ((symbol? datum) symbol?)
          ((pair? datum) pair?)
          ((procedure? datum) procedure?)
          ((char? datum) char?)
          ((input-port? datum) input-port?)
          ((output-port? datum) output-port?)
          ((port? datum) port?)
          ((vector? datum) vector?)
          ((promise? datum) promise?)
          ((bytevector? datum) bytevector?)
          ((boolean? datum) boolean?)
          ((null? datum) null?)
          ((error-object? datum) error-object?)
          ((exact-integer? datum) exact-integer?)
          ((integer? datum) integer?)
          ((real? datum) real?)
          ((complex? datum) complex?)
          ((number? datum) number?)
          (else #f)))
       (define (type-of datum)
         (check-of datum))

       (define (procedure-checks-of proc)
         #f)
       (define (procedure-types-of proc)
         #f)

       (define (check->sexp check)
         #f)
       (define (type->check type)
         #f)
       (define (type->sexp type)
         #f)))))
