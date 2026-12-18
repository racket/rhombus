#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/proc-name
                     "name-root.rkt"
                     "pack.rkt"
                     "macro-result.rkt"
                     (submod "interface-meta.rkt" for-static-info)
                     "syntax-wrap.rkt")
         "space.rkt"
         "space-provide.rkt"
         "interface-clause.rkt"
         "macro-macro.rkt"
         "definition.rkt"
         "bounce-to-definition.rkt")

(provide (for-syntax
          (for-space rhombus/namespace
                     interface_clause_meta)))

(define+provide-space interface_clause rhombus/interface_clause
  #:fields
  (macro))

(begin-for-syntax
  (define-name-root interface_clause_meta
    #:fields
    (space)))

(define-for-syntax space
  (space-syntax rhombus/interface_clause))

(define-identifier-syntax-definition-transformer macro
  rhombus/interface_clause
  #:extra ([#:info get-interface-data-static-infos value])
  #'make-interface-clause-transformer)

(define-for-syntax (make-interface-clause-transformer proc)
  (interface-clause-transformer
   (lambda (stx data)
     (define defns (syntax-parse stx
                     [(head . tail) (proc (pack-tail #'tail) #'head data)]))
     (unless (syntax*? defns)
       (raise-bad-macro-result (proc-name proc) "`interface` clause" defns
                               #:single-group? #f))
     (datum->syntax #f (unpack-multi defns proc #f)))))

;; See use of `bounce-to-definition` in "class-clause-macro.rkt"
(define-interface-clause-syntax macro
  (interface-clause-transformer
   (lambda (stx data)
     (bounce-to-definition (defn-quote macro) stx))))
