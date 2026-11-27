#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "key-comp-property.rkt")

(provide same-hash?
         same-hash-empty)

(define (same-hash? a b)
  (cond
    [(hash-equal-always? a) (hash-equal-always? b)]
    [(hash-eq? a) (hash-eq? b)]
    [(hash-eqv? a) (hash-eqv? b)]
    [(hash-equal? a)
     (and (hash-equal? b)
          (eq? (custom-map-ref a #f)
               (custom-map-ref b #f)))]
    [else #f]))

(define (same-hash-empty ht)
  (cond
    [(hash-equal-always? ht) #hashalw()]
    [(hash-eq? ht) #hasheq()]
    [(hash-eqv? ht) #hasheqv()]
    [(custom-map-ref ht #f)
     => (lambda (cm)
          ((custom-map-get-empty cm)))]
    [else #hash()]))
