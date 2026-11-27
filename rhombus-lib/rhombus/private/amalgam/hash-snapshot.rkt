#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require racket/mutability
         "same-hash.rkt")

(provide hash-snapshot)

(define (hash-snapshot ht)
  (if (immutable-hash? ht)
      ht
      (for/fold ([new-ht (same-hash-empty ht)])
                ([(key val) (in-hash ht)])
        (hash-set new-ht key val))))
