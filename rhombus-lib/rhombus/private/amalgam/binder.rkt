#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "../version-case.rkt")

(provide add-binder
         add-binders)

;; TEMP use 'origin for older Racket versions to support renaming
(define binder-prop
  (meta-if-version-at-least
   "9.4.0.7" ; proxy for Check Syntax with the fix for multiple binders
   'disappeared-binding
   'origin))

(define (add-binder id stx)
  (define p (syntax-property stx binder-prop))
  (syntax-property stx binder-prop (if p (cons id p) id)))

(define (add-binders ids stx)
  (cond
    [(null? ids) stx]
    [else
     (define p (syntax-property stx binder-prop))
     (syntax-property stx binder-prop (if p (cons ids p) ids))]))
