#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide maybe-list-tail)

(define (maybe-list-tail l n)
  (or (and (eqv? n 0)
           l)
      (and (pair? l)
           (maybe-list-tail (cdr l) (sub1 n)))))

