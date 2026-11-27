#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require syntax/parse/pre
         (for-syntax racket/base
                     syntax/parse/pre
                     "srcloc.rkt"
                     "entry-point-adjustment.rkt")
         "macro-rhs.rkt"
         "entry-point.rkt"
         "pack.rkt")

(provide class-transformer)

(define-syntax (class-transformer stx)
  (syntax-parse stx
    [(_ #:single stx rhs)
     (parse-operator-definition-rhs
      #'stx
      #'rhs
      '#f
      #'wrap-prefix
      #f
      #:adjustments no-adjustments)]
    [(_ #:multi stx rhss)
     (parse-operator-definitions-rhs
      #'stx
      (syntax->list #'rhss)
      '#f
      #'wrap-prefix
      #f
      #f
      #:adjustments no-adjustments)]
    [(_ [#:stx stx g])
     ;; Use `syntax-parse` instead of `#:with` so that an error is reported against
     ;; `g` instead of the synthesized `class-transformer` form
     (syntax-parse (respan #'g)
       #:context #'stx
       [(~var lam (:entry-point no-adjustments)) #'lam.parsed])]))

(define (wrap-prefix order precedence protocol proc)
  (lambda (stx)
    (syntax-parse (unpack-tail stx #f #f)
      [(head . tail) (proc (pack-tail #'tail) #'head)])))
