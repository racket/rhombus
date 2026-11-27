#lang racket/base
(require (for-syntax racket/base
                     version/utils))

;; Support for `#:unsafe-cross-phase-persistent` and the companion
;; `syntax-local-state-ref` and `syntax-local-state-set!` functions,
;; which were added in Racket v9.4.0.8. For earlier versions,
;; `(declare-unsafe-cross-phase-persistent)` expands to nothing, and
;; the state functions use a table local to this module's instance;
;; since this module is not cross-phase persistent in that case, it is
;; instantiated anew for each module expansion that uses it at compile
;; time, which makes the table local to the expansion.

(provide declare-unsafe-cross-phase-persistent)

(define-syntax (if-cross-phase-persistent-supported stx)
  (syntax-case stx ()
    [(_ yes no)
     (if (version<? (version) "9.4.0.8")
         #'no
         #'yes)]))

(define-syntax (declare-unsafe-cross-phase-persistent stx)
  (syntax-case stx ()
    [(_)
     #'(if-cross-phase-persistent-supported
        (#%declare #:unsafe-cross-phase-persistent)
        (begin))]))

(declare-unsafe-cross-phase-persistent)

(if-cross-phase-persistent-supported
 (provide syntax-local-state-ref
          syntax-local-state-set!)
 (begin
   (provide syntax-local-state-ref
            syntax-local-state-set!)
   (define state (make-ephemeron-hasheq))
   (define (syntax-local-state-ref key [failure-result
                                        (lambda ()
                                          (raise-arguments-error 'syntax-local-state-ref
                                                                 "no value found for key"
                                                                 "key" key))])
     (unless (symbol? key) (raise-argument-error 'syntax-local-state-ref "symbol?" key))
     (hash-ref state key failure-result))
   (define (syntax-local-state-set! key v)
     (unless (symbol? key) (raise-argument-error 'syntax-local-state-set! "symbol?" key))
     (hash-set! state key v))))
