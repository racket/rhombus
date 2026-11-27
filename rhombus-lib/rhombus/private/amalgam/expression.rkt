#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     "../cpp.rkt" ; for `syntax-local-state-ref`, etc.
                     syntax/parse/pre
                     enforest/operator
                     enforest/property
                     enforest/proc-name
                     enforest/syntax-local
                     "introducer.rkt"
                     "expression-space.rkt"
                     (for-syntax racket/base)
                     "macro-result.rkt"
                     "syntax-wrap.rkt")
         (only-in "definition.rkt"
                  in-defn-space
                  definition-transformer-ref
                  definition-sequence-transformer-ref)
         (only-in "declaration.rkt"
                  in-decl-space
                  declaration-transformer-ref)
         (only-in "nestable-declaration.rkt"
                  nestable-declaration-transformer-ref))

(begin-for-syntax
  (provide (property-out expression-prefix-operator)
           (property-out expression-infix-operator)

           expression-transformer

           expression-repeatable-prefix-operator?
           expression-repeatable-transformer
           expression-repeatable-prefix-operator-statinfos
           
           make-identifier-expression

           check-expression-result
           
           in-expression-space
           expr-quote
           out-of-expression-space

           (struct-out expression-prefix+infix-operator)))

(module+ for-top-expand
  (provide (for-syntax check-unbound-identifier-early!)))

(begin-for-syntax
  (property expression-prefix-operator prefix-operator)
  (property expression-infix-operator infix-operator)

  (define (expression-transformer proc)
    (expression-prefix-operator #f '((default . stronger)) 'macro proc))

  ;; shortcut for an expression binding that can be used by itself like
  ;; an identifier in a repetition; this is a little bit of a cheat, so use
  ;; it only for things that are rename-transformer-like
  (struct expression-repeatable-prefix-operator expression-prefix-operator (statinfos))
  (define (expression-repeatable-transformer proc [statinfos #f])
    (expression-repeatable-prefix-operator #f '((default . stronger)) 'macro proc statinfos))

  ;; Local to the current module expansion, since this module's instance
  ;; is shared (cross-phase persistent); the check applies only at the
  ;; phase where it was requested (normally phase 0 of a module), and
  ;; not to, say, meta code that can have forward references
  (define early-unbound-key (gensym 'early-unbound))
  (define (check-unbound-identifier-early!)
    (syntax-local-state-set! early-unbound-key (syntax-local-phase-level)))
  (define (early-unbound?)
    (eqv? (syntax-local-state-ref early-unbound-key #f)
          (syntax-local-phase-level)))

  (define (make-identifier-expression id)
    (unless (identifier-binding id)
      (define alt-v
        (or (syntax-local-value* (in-defn-space id)
                                 (lambda (v)
                                   (or (definition-transformer-ref v)
                                       (definition-sequence-transformer-ref v))))
            (syntax-local-value* (in-decl-space id)
                                 (lambda (v)
                                   (or (nestable-declaration-transformer-ref v)
                                       (declaration-transformer-ref v))))))
      (when alt-v
        (raise-syntax-error #f
                            (string-append
                             "misuse as an expression"
                             (cond
                               [(nestable-declaration-transformer-ref alt-v)
                                ";\n allowed only in a declaration context"]
                               [(declaration-transformer-ref alt-v)
                                ";\n allowed only in a non-nested declaration context"]
                               [(or (definition-transformer-ref alt-v)
                                    (definition-sequence-transformer-ref alt-v))
                                ";\n allowed only in a definition context"]
                               [else ""]))
                            id))
      (when (early-unbound?)
        ;; within a module, report unbound identifiers early;
        ;; otherwise, enforestation may continue and assume an
        ;; expression where some other kind of form was intended,
        ;; leading to confusing error messages; the trade-off is
        ;; that we don't compile some things that could (would?)
        ;; end up reporting a use before definition
        (raise-syntax-error #f "unbound identifier" id)))
    id)

  (define (check-expression-result form proc)
    (unless (syntax*? form) (raise-bad-macro-result (proc-name proc) "expression" form))
    (syntax-unwrap form))

  (define-syntax (expr-quote stx)
    (syntax-case stx ()
      [(_ id) #`(quote-syntax id)])))

(begin-for-syntax
  (struct expression-prefix+infix-operator (prefix infix)
    #:property prop:expression-prefix-operator (lambda (self) (expression-prefix+infix-operator-prefix self))
    #:property prop:expression-infix-operator (lambda (self) (expression-prefix+infix-operator-infix self))))
