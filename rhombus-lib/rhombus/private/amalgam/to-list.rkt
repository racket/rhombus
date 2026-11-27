#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require racket/treelist
         racket/mutable-treelist
         racket/flonum
         racket/fixnum
         "range-struct.rkt"
         (submod "range-struct.rkt" descending)
         "annotation-failure.rkt")

(provide prop:Listable Listable? Listable-ref

         listable?
         to-list
         to-treelist
         maybe-list->treelist

         set-range->list!
         set-descending-range->list!)

(define list-range->list (lambda (v) null))
(define list-range->treelist (lambda (v) empty-treelist))

(define descending-list-range->list (lambda (v) null))
(define descending-list-range->treelist (lambda (v) empty-treelist))

(define (set-range->list! ->list ->treelist)
  (set! list-range->list ->list)
  (set! list-range->treelist ->treelist))

(define (set-descending-range->list! ->list ->treelist)
  (set! descending-list-range->list ->list)
  (set! descending-list-range->treelist ->treelist))

(define-values (prop:Listable Listable? Listable-ref)
  (make-struct-type-property 'Listable))

(define (listable? v)
  (or (treelist? v)
      (list? v)
      (vector? v)
      (mutable-treelist? v)
      (list-range? v)
      (descending-list-range? v)
      (flvector? v)
      (fxvector? v)
      (Listable? v)))

(define (to-list who v)
  (cond
    [(treelist? v) (treelist->list v)]
    [(list? v) v]
    [(vector? v) (vector->list v)]
    [(mutable-treelist? v) (mutable-treelist->list v)]
    [(list-range? v) (list-range->list v)]
    [(descending-list-range? v) (descending-list-range->list v)]
    [(flvector? v) (for/list ([fl (in-flvector v)]) fl)]
    [(fxvector? v) (for/list ([fx (in-fxvector v)]) fx)]
    [(general-to-treelist who v) => treelist->list]
    [else #f]))

(define (to-treelist who v)
  (cond
    [(treelist? v) v]
    [(list? v) (list->treelist v)]
    [(vector? v) (vector->treelist v)]
    [(mutable-treelist? v) (mutable-treelist-snapshot v)]
    [(list-range? v) (list-range->treelist v)]
    [(descending-list-range? v) (descending-list-range->treelist v)]
    [(flvector? v) (for/treelist ([fl (in-flvector v)]) fl)]
    [(fxvector? v) (for/treelist ([fx (in-fxvector v)]) fx)]
    [else (general-to-treelist who v)]))

(define (general-to-treelist who v)
  (define methods (Listable-ref v #f))
  (cond
    [(not methods)
     (and who
          (raise-annotation-failure who v "Listable"))]
    [else
     (define lst ((vector-ref methods 0) v))
     ;; guarded by method result
     lst]))

(define (maybe-list->treelist v)
  (cond
    [(pair? v) (list->treelist v)]
    [(null? v) empty-treelist]
    [else v]))
