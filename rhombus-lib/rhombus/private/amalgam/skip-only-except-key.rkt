#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide skip-only/except-space-key)

(define skip-only/except-space-key (gensym 'skip-only/except-space))
