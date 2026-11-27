#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base)
         "static-info.rkt")

(provide (for-syntax fixnum-statinfo?))

(define-static-info-key-syntax/provide #%fixnum
  (static-info-key (lambda (a b) (or (syntax-e a) (syntax-e b)))
                   (lambda (a b) (and (syntax-e a) (syntax-e b)))))

(define-for-syntax (fixnum-statinfo? form [repet? #f])
  (define v (syntax-local-static-info form #'#%fixnum))
  (and v (syntax-e v)))
