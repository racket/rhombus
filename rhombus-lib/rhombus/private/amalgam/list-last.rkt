#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide list-last)

(define (list-last l)
  (if (null? (cdr l))
      (car l)
      (list-last (cdr l))))
