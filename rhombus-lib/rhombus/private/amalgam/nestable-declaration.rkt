#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/stx
                     enforest/transformer
                     enforest/property
                     enforest/proc-name
                     "macro-result.rkt"))

(begin-for-syntax
  (provide (property-out nestable-declaration-transformer)

           check-nestable-declaration-result)

  (property nestable-declaration-transformer transformer)

  (define (check-nestable-declaration-result forms proc name-prefix effect-id)
    (unless (stx-list? forms) (raise-bad-macro-result (proc-name proc) "declarations" forms))
    forms))
