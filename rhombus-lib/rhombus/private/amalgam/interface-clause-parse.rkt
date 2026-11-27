#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre)
         "class-clause-parse.rkt"
         (submod "class-clause-parse.rkt" for-interface))

(provide (for-syntax parse-annotation-options
                     parse-options
                     class-clause-accum
                     extract-internal-ids))

;; interface clause forms are defined in "class-clause-parse.rkt"

(define-for-syntax (parse-annotation-options orig-stx forms stx-paramss)
  (syntax-parse forms
    #:context orig-stx
    [((_ clause-parsed) ...)
     (define clauses (syntax->list #'(clause-parsed ...)))
     (let loop ([clauses clauses] [options #hasheq()])
       (cond
         [(null? clauses) options]
         [else
          (define clause (car clauses))
          (define new-options
            (syntax-parse clause
              [(#:internal id)
               (hash-set options 'internals (cons #'id (hash-ref options 'internals '())))]
              [(#:extends (id name) ...)
               (hash-set
                (hash-set options 'extends (append (reverse (syntax->list #'(id ...)))
                                                   (hash-ref options 'extends '())))
                'extends-name (append (reverse (syntax->list #'(name ...)))
                                      (hash-ref options 'extends-name '())))]
              [(#:annotation block)
               (when (hash-has-key? options 'annotation-rhs)
                 (raise-syntax-error #f "multiple annotation clauses" orig-stx clause))
               (hash-set options 'annotation-rhs (extract-rhs #'block))]
              [((~or* #:method #:override #:abstract #:abstract-override
                      #:property #:override-property
                      #:abstract-property #:abstract-override-property) . _)
               (hash-set options 'has-non-final-method? #t)]
              [(#:static-infos expr)
               (hash-set options 'static-infoss (cons #'expr (hash-ref options 'static-infoss '())))]
              [(#:implementable id)
               (when (hash-has-key? options 'implementable)
                 (raise-syntax-error #f "multiple implementable name clauses" orig-stx clause))
               (hash-set options 'implementable #'id)]
              [_ options]))
          (loop (cdr clauses) new-options)]))]))

(define-for-syntax (parse-options orig-stx forms stx-paramss)
  (syntax-parse forms
    #:context orig-stx
    [((_ clause-parsed) ...)
     (define clauses (syntax->list #'(clause-parsed ...)))
     (let loop ([clauses clauses] [stx-paramss (syntax->list stx-paramss)] [options #hasheq()])
       (cond
         [(null? clauses) options]
         [else
          (define clause (car clauses))
          (define new-options
            (syntax-parse clause
              [(#:internal id) ; checked in `parse-annotation-options`
               (hash-set options 'internals (cons #'id (hash-ref options 'internals #'id)))]
              [(#:extends (id name) ...)
               (hash-set
                (hash-set options 'extends (append (reverse (syntax->list #'(id ...)))
                                                   (hash-ref options 'extends '())))
                'extends-name (append (reverse (syntax->list #'(name ...)))
                                      (hash-ref options 'extends-name '())))]
              [(#:implementable id) ; checked in `parse-annotation-options`
               (hash-set options 'implementable #'id)]
              [(#:expression rhs)
               (when (hash-has-key? options 'expression-macro-rhs)
                 (raise-syntax-error #f "multiple expression macro clauses" orig-stx clause))
               (hash-set options 'expression-macro-rhs (extract-rhs #'rhs))]
              [(#:constructor id binders forward-rets rhs)
               (when (hash-has-key? options 'constructor-rhs)
                 (raise-syntax-error #f "multiple constructor clauses" orig-stx clause))
               (let* ([options (hash-set options 'constructor-rhs #'rhs)]
                      [options (hash-set options 'constructor-stx-params (car stx-paramss))]
                      [options (if (syntax-e #'id)
                                   (hash-set options 'constructor-name #'id)
                                   options)]
                      [options (if (syntax-e #'binders)
                                   (hash-set options 'constructor-binders (syntax->list #'binders))
                                   options)]
                      [options (if (syntax-e #'forward-rets)
                                   (hash-set options 'constructor-forward-rets #'forward-rets)
                                   options)])
                 options)]
              [(#:annotation block) ; checked in `parse-annotation-options`
               (hash-set options 'annotation-rhs (extract-rhs #'block))]
              [(#:dot name block)
               (hash-set options 'dots (cons (cons #'name (extract-rhs #'block))
                                             (hash-ref options 'dots null)))]
              [(#:static-infos expr)
               (hash-set options 'static-infoss (cons #'expr (hash-ref options 'static-infoss '())))]
              [(#:primitive-property prop-id val-id)
               (hash-set options 'primitive-properties
                         (cons (cons #'prop-id #'val-id)
                               (hash-ref options 'primitive-properties null)))]
              [(#:post-forms (form ...)) ; added directly in "class-step.rkt"
               (hash-set options 'post-forms (syntax->list #'(form ...)))]
              [_
               (parse-method-clause orig-stx options clause (car stx-paramss))]))
          (loop (cdr clauses) (cdr stx-paramss) new-options)]))]))
