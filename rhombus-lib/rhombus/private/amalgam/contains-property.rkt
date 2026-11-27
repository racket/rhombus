#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide prop:contains
         contains-ref)

(define-values (prop:contains has-contains? contains-ref)
  (make-struct-type-property 'contains))
