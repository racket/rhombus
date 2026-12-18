#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     "name-root.rkt"
                     "group.rkt"
                     "pack.rkt"
                     (submod "syntax-object.rkt" for-quasiquote)
                     (only-in "static-info.rkt"
                              get-empty-static-infos))
         "space.rkt"
         "space-provide.rkt"
         (submod "dot.rkt" for-dot-provider)
         "macro-macro.rkt"
         "wrap-expression.rkt"
         "repetition.rkt")

(provide (for-syntax
          (for-space rhombus/namespace
                     dot_meta)))

(module+ for-compose
  (provide (for-syntax wrap-dot-provider-transformer)))

(define+provide-space dot rhombus/dot
  #:fields
  (macro))

(begin-for-syntax
  (define-name-root dot_meta
    #:fields
    (space)))

(define-for-syntax space
  (space-syntax rhombus/dot))

(define-identifier-syntax-definition-transformer macro
  rhombus/dot
  #:extra ([#:is_static get-empty-static-infos value]
           [#:is_repet get-empty-static-infos value]
           [#:tail get-syntax-static-infos pattern])
  #:report-keywords
  #'make-dot-provider-transformer)

(define-for-syntax (make-dot-provider-transformer proc provided-kws)
  (dot-provider (wrap-dot-provider-transformer proc
                                               (and (memq '#:is_repet provided-kws) #t))))

(define-for-syntax (wrap-dot-provider-transformer proc handled-repet?)
  (lambda (left dot right tail static? repetition? success-k fail-k)
    (cond
      [(and repetition? (not handled-repet?)) (fail-k)]
      [else
       (define (wrap e) (if repetition?
                            (syntax-parse (regroup #`(#,e))
                              [rep::repetition #'rep.parsed]
                              [_
                               (log-error "oops ~s" e)
                               e]) ; leave it to the macro driver to complain
                            (wrap-expression e)))
       (call-with-values
        (lambda () (proc (pack-tail #`((parsed #,(if repetition? '#:rhombus/repet '#:rhombus/expr) #,left)
                                       #,dot
                                       #,right))
                         dot
                         static?
                         repetition?
                         (pack-tail tail)))
        (case-lambda
          [(e)
           (cond
             [e (success-k (wrap e) tail)]
             [else
              (fail-k)])]
          [(e tail)
           (if e
               (success-k (wrap e) (unpack-tail tail proc #f))
               (fail-k))]))])))
