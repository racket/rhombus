#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/proc-name
                     "name-root.rkt"
                     "pack.rkt"
                     "macro-result.rkt")
         "space.rkt"
         "space-provide.rkt"
         "for-clause.rkt"
         "macro-macro.rkt")

(provide (for-syntax
          (for-space rhombus/namespace
                     for_clause_meta)))

(define+provide-space for_clause rhombus/for_clause
  #:fields
  (macro))

(begin-for-syntax
  (define-name-root for_clause_meta
    #:fields
    (space)))

(define-for-syntax space
  (space-syntax rhombus/for_clause))

(define-identifier-syntax-definition-transformer macro
  rhombus/for_clause
  #'make-for-clause-transformer)

(define-for-syntax (make-for-clause-transformer proc)
  (for-clause-transformer
   (lambda (stx)
     (define defns (syntax-parse stx
                     [(head . tail) (proc (pack-tail #'tail) #'head)]))
     (unless (syntax? defns)
       (raise-bad-macro-result (proc-name proc) "`for` clause" defns))
     #`(#:splice #,@(unpack-multi defns proc #f)))))
