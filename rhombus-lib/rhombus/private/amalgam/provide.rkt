#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     racket/provide-transform))

(provide for-spaces)

(define-syntax for-spaces
  (make-provide-pre-transformer
   (lambda (stx space+phases)
     (syntax-parse stx
       [(_ (space ...) out ...)
        #`(combine-out (for-space space out ...)
                       ...)]))))
