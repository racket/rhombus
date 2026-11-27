#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre))

(provide (for-syntax is-sequence-pattern?))

;; Make sure that any pattern matching a sequence of terms is
;; wrapped with `~seq`, so we can recognize it
(define-for-syntax (is-sequence-pattern? pat)
  (syntax-parse pat
    [((~datum ~seq) . _) #t]
    [((~datum ~and) ((~datum ~seq) . _) . _) #t]
    [((~datum ~delimit-cut) p) (is-sequence-pattern? #'p)]
    [_ #f]))
