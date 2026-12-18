#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require enforest/syntax-local
         "srcloc.rkt")

(provide (struct-out extension-rename-transformer)
         make-extension-rename-transformer
         maybe-extension-rename-transformer
         extension-rename-transformer-alias-target)

(struct extension-rename-transformer (id extends-ids alias?)
  #:property prop:rename-transformer (lambda (self)
                                       (syntax-property (extension-rename-transformer-id self)
                                                        'not-free-identifier=? #t)))

(define (make-extension-rename-transformer id extends [alias? #f])
  (extension-rename-transformer id extends alias?))

(define (maybe-extension-rename-transformer id extends [alias? #f])
  (if (syntax-e extends)
      (make-extension-rename-transformer id extends alias?)
      (make-rename-transformer id)))

(define (extension-rename-transformer-alias-target id)
  (define target
    (syntax-local-value* id (lambda (v)
                              (and (extension-rename-transformer? v)
                                   (extension-rename-transformer-alias? v)
                                   (extension-rename-transformer-id v)))))
  (and target
       (relocate-id id (syntax-local-introduce target))))
