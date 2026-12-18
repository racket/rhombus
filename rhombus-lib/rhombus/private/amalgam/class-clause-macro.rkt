#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/proc-name
                     "name-root.rkt"
                     "pack.rkt"
                     "macro-result.rkt"
                     (submod "class-meta.rkt" for-static-info)
                     (only-in "static-info.rkt"
                              get-empty-static-infos)
                     "syntax-wrap.rkt")
         "space.rkt"
         "space-provide.rkt"
         "class+interface.rkt"
         "class-clause.rkt"
         "name-root.rkt"
         "macro-macro.rkt"
         "definition.rkt"
         "bounce-to-definition.rkt")

(provide (for-syntax
          (for-space rhombus/namespace
                     class_clause_meta))
         (for-space rhombus/namespace
                    class_and_interface_clause))

(define+provide-space class_clause rhombus/class_clause
  #:fields
  (macro))

(begin-for-syntax
  (define-name-root class_clause_meta
    #:fields
    (space)))

(define-for-syntax space
  (space-syntax rhombus/class_clause))

(define-name-root class_and_interface_clause
  #:fields
  ([macro both_macro]))

(define-identifier-syntax-definition-transformer macro
  rhombus/class_clause
  #:extra ([#:info get-class-data-static-infos value])
  #'make-class-clause-transformer)

(define-identifier-syntax-definition-transformer both_macro
  #:multi (rhombus/class_clause
           rhombus/interface_clause)
  #:extra ([#:info get-empty-static-infos value])
  #'make-class-and-interface-clause-transformer)

(define-for-syntax (make-class-clause-transformer proc)
  (class-clause-transformer
   (build-transformer proc)))

(define-for-syntax (make-class-and-interface-clause-transformer proc)
  (make-class+interface-clause-transformer
   (build-transformer proc)))

(define-for-syntax (build-transformer proc)
  (lambda (stx data)
    (define defns (syntax-parse stx
                    [(head . tail) (proc (pack-tail #'tail) #'head data)]))
    (unless (syntax*? defns)
      (raise-bad-macro-result (proc-name proc) "`class` clause" defns
                              #:single-group? #f))
    (datum->syntax #f (unpack-multi defns proc #f))))

;; Binding as a class clause ensures that use within a `class` takes
;; effect for later `class forms
(define-class-clause-syntax macro
  (class-clause-transformer
   (lambda (stx data)
     (bounce-to-definition (defn-quote macro) stx))))
(define-class-clause-syntax both_macro
  (make-class+interface-clause-transformer
   (lambda (stx data)
     (bounce-to-definition (defn-quote both_macro) stx))))
