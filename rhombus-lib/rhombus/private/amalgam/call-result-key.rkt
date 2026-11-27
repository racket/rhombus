#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base)
         "static-info.rkt")

(provide #%dependent-result)

(define-static-info-key-syntax/provide #%call-result
  (static-info-key static-infos-result-or
                   static-infos-result-and))
