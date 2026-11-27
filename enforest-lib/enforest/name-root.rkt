#lang racket/base
(begin (require "private/cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require racket/base
         syntax/stx
         "property.rkt"
         "syntax-local.rkt"
         "proc-name.rkt"
         "private/transform.rkt")

(provide (property-out name-root)
         name-root-proc)

(module+ for-parse
  (provide apply-name-root
           name-root-ref-root))

(property name-root (proc))
  
(define (apply-name-root op-stx lxc in-space stxes)
  (define proc (name-root-proc lxc))
  (define-values (target tail)
    (call-as-transformer
     op-stx
     (list (transform-out stxes))
     syntax-track-origin #f
     (lambda (stxes)
       (define-values (target tail) (proc in-space stxes))
       (unless (or (identifier? target)
                   (and (syntax? target)
                        (pair? (syntax-e target))
                        (eq? 'op (syntax-e (car (syntax-e target))))))
         (raise-result-error (proc-name proc) "identifier-or-operator?" target))
       (values target tail))))
  (check-transformer-result (transform-in target)
                            (transform-in tail)
                            proc))

(define (name-root-ref-root v ref)
  (ref v))
