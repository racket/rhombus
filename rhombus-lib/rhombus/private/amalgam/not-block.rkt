#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre))

(provide (for-syntax :not-block))

(begin-for-syntax
  (define-syntax-class :not-block
    #:description "a non-block term"
    #:opaque
    #:datum-literals (op parens braces brackets quotes parsed)
    (pattern _:identifier)
    (pattern _:keyword)
    (pattern (op . _))
    (pattern (parens . _))
    (pattern (braces . _))
    (pattern (brackets . _))
    (pattern (quotes . _))
    (pattern (parsed . _))))
