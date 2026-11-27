#lang racket/base
(begin (require "private/cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide proc-name)

(define (proc-name proc)
  (define s (object-name proc))
  (if (symbol? s)
      s
      'transformer-procedure))
