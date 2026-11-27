#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     "introducer.rkt"))

(provide (for-syntax in-dot-provider-space))

(begin-for-syntax
  (define in-dot-provider-space (make-interned-syntax-introducer/add 'rhombus/dot)))
