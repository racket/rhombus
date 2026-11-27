#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     "interface-parse.rkt")
         "provide.rkt"
         (only-in "class-desc.rkt" define-class-desc-syntax))

(provide (for-spaces (rhombus/class)
                     Callable))

(define-values (prop:Callable Callable? Callable-ref)
  (make-struct-type-property 'Callable
                             #f
                             ;; prop:procedure should be in this list, but
                             ;; we have to handle it more directly
                             ;; to get the arity right; direct handling also
                             ;; lets us supply the method-as-function directly
                             ;; as the property value; direct handling is
                             ;; implemented by `able-method-as-property`
                             ;; in "class-able.rkt"
                             (list)))

(define-class-desc-syntax Callable
  (interface-desc-maker
   (lambda ()
     (interface-desc #'()
                     '#(#&call)
                     #'#(#:abstract)
                     (hasheq 'call 0)
                     #hasheq()
                     '()
                     #f
                     #'()
                     '(call)
                     ;; --------------------
                     #'Callable
                     #'Callable
                     #'prop:Callable
                     #'prop:Callable
                     #'Callable-ref
                     #'Callable-ref
                     #t
                     #f
                     null))))
