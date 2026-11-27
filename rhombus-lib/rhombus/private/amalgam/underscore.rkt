#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     "annotation-string.rkt")
         "provide.rkt"
         "expression.rkt"
         "binding.rkt")

(provide (for-spaces (#f
                      rhombus/bind)
                     (rename-out [rhombus_ _])))

(define-syntax rhombus_
  (expression-transformer
   (lambda (stx)
     (syntax-parse stx
       [(form-id . tail)
        (raise-syntax-error #f
                            (string-append "not allowed as an expression;\n"
                                           " only allowed as binding pattern or anonymous-function argument,\n"
                                           " and use isn't an allowed position to create a function")
                            #'form-id)]))))

(define-binding-syntax rhombus_
  (binding-transformer
   (lambda (stx)
     (syntax-parse stx
       [(form-id . tail)
        (values (binding-form #'ignored-info
                              #'#f)
                #'tail)]))))

(define-syntax (ignored-info stx)
  (syntax-parse stx
    [(_ static-infos _)
     (binding-info annotation-any-string
                   #'ignored
                   #'static-infos
                   #'()
                   #'empty-oncer
                   #'always-succeed
                   #'()
                   #'nothing-commit
                   #'nothing-bind
                   #'())]))

(define-syntax (nothing-commit stx)
  (syntax-parse stx
    [(_ _ _ _) #'(begin)]))

(define-syntax (nothing-bind stx)
  (syntax-parse stx
    [(_ _ _ _) #'(begin)]))
