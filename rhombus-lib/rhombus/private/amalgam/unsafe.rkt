#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre)
         "declaration.rkt")

(provide (for-space rhombus/decl
                    use_unsafe))

(define-decl-syntax use_unsafe
  (declaration-transformer
   (lambda (stx)
     (syntax-parse stx
       [(_) (list #`(#%declare #:unsafe))]))))
