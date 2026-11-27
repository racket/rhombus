#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base)
         "static-info.rkt")

(define-static-info-key-syntax/provide #%sequence-element
  (static-info-key static-infos-or
                   static-infos-and))
