#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "group.rkt")
(require enforest/proc-name
         "realm.rkt")

(provide tail-returner)

(define-syntax tail-returner
  (syntax-rules ()
   [(_ #:empty-tail empty-tail proc e)
    (call-with-values
     (lambda () e)
     (case-lambda
       [(form new-tail) (values form new-tail)]
       [(form) (values form empty-tail)]
       [args (wrong-result proc args)]))]
   [(_ proc e)
    (tail-returner #:empty-tail (regroup #'()) proc e)]))

(define (wrong-result proc args)
  (apply raise-result-arity-error* (proc-name proc) rhombus-realm 1 #f args))

