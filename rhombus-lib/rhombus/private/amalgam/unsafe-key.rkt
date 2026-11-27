#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base)
         "static-info.rkt")

(define-static-info-key-syntax/provide #%unsafe
  (static-info-key (lambda (a b)
                     (or a b))
                   (lambda (a b)
                     (and (identifier? a)
                          (identifier? b)
                          (free-identifier=? a b)
                          a))))
