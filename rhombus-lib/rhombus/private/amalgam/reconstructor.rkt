#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide prop:reconstructor
         reconstructor-ref)

(define-values (prop:reconstructor reconstructor? reconstructor-ref)
  (make-struct-type-property 'reconstructor))
