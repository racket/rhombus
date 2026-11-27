#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base))

(provide identifier-binding*
         identifier-distinct-binding*)

(define (identifier-binding* id1 [phase (syntax-local-phase-level)])
  (identifier-binding id1 phase #t))

(define (identifier-distinct-binding* id1 id2 [phase (syntax-local-phase-level)])
  (identifier-distinct-binding id1 id2 phase #t))
