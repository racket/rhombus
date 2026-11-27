#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     "group.rkt")
         "parens.rkt")

(provide (for-syntax :else-clause))

(begin-for-syntax
  (define-syntax-class :else-clause
    #:description "`~else` clause"
    #:opaque
    #:attributes (rhs)
    #:datum-literals (group)
    (pattern (_::block (group #:else (~and rhs (_::block . _)))))
    (pattern (_::block (group #:else t ...+))
             #:with rhs (regroup #`(t ...)))))
