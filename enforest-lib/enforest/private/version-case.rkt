#lang racket/base
(begin (require "cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     version/utils))

(provide meta-if-version-at-least)

(define-syntax (meta-if-version-at-least stx)
  (syntax-parse stx
    [(_ vers a b)
     (if (version<? (version) (syntax-e #'vers))
         #'b
         #'a)]))
