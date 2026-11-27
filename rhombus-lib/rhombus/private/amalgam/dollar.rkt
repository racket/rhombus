#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre)
         "provide.rkt"
         "placeholder.rkt")

(provide (for-spaces (#f
                      rhombus/bind)
                     $))

(define-placeholder-syntax $
  "misuse outside of a template"
  "misuse outside of a pattern")
