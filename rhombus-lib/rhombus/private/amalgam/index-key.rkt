#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base)
         "static-info.rkt")

(define-static-info-key-syntax/provide #%index-get
  (static-info-key static-info-identifier-or
                   static-info-identifier-and))

(define-static-info-key-syntax/provide #%index-set
  (static-info-key static-info-identifier-or
                   static-info-identifier-and))
