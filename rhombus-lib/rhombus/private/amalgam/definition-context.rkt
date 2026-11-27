#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide (struct-out definition-context))

(struct definition-context (def-ctx expand-context params-box track-box)
  #:reflection-name 'DefinitionContext)
