#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide (struct-out range)
         (struct-out sequence-range)
         (struct-out list-range))

(module+ descending
  (provide (struct-out descending-range)
           (struct-out descending-list-range)))

(struct range () #:authentic)
(struct sequence-range range () #:authentic)
(struct list-range sequence-range () #:authentic)

(struct descending-range () #:authentic)
(struct descending-list-range descending-range () #:authentic)
