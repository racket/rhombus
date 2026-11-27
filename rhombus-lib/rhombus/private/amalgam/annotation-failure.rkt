#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "binding-failure.rkt")

(provide raise-annotation-failure)

(define (raise-annotation-failure who val ctc)
  (raise-binding-failure who "value" val ctc))
