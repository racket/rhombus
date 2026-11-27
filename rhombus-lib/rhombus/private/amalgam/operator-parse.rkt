#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require syntax/parse/pre)

(provide :operator
         :operator-or-identifier)

(define-syntax-class :operator
  #:attributes (name)
  #:description "an operator"
  #:opaque
  (pattern ((~datum op) name)))

(define-syntax-class :operator-or-identifier
  #:attributes (name)
  (pattern ::operator)
  (pattern name:identifier))
