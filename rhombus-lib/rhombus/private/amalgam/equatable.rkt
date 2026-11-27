#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     "interface-parse.rkt"
                     "class-method-result.rkt")
         racket/hash-code
         "provide.rkt"
         "name-root.rkt"
         "annotation-failure.rkt"
         (only-in "class-desc.rkt" define-class-desc-syntax)
         "define-arity.rkt"
         "call-result-key.rkt"
         "number.rkt")

(provide (for-spaces (rhombus/class
                      rhombus/namespace)
                     Equatable))

(define-values (prop:Equatable Equatable? Equatable-ref)
  (make-struct-type-property
   'Equatable
   #false
   (list (cons prop:equal+hash (lambda (_) bounced-equal+hash-implementation)))))

(define (bounce-to-equal-mode-proc this other recur mode)
  (if mode
      (equal-now-recur-internal-method this other recur)
      (equal-recur-internal-method this other recur)))

(define (bounce-to-hash-mode-proc this recur mode)
  (if mode
      (hash-now-recur-internal-method this recur)
      (hash-recur-internal-method this recur)))

(define bounced-equal+hash-implementation
  (list bounce-to-equal-mode-proc bounce-to-hash-mode-proc))

(define-class-desc-syntax Equatable
  (interface-desc-maker
   (lambda ()
     (interface-desc #'()
                     '#(#&equals #&hash_code #&now_equals #&now_hash_code)
                     #'#(#:abstract
                         #:abstract
                         Equatable.now_equals
                         Equatable.now_hash_code)
                     (hasheq 'equals 0
                             'hash_code 1
                             'now_equals 2
                             'now_hash_code 3)
                     (hasheq 'equals #'equals-result
                             'hash_code #'hash-code-result
                             'now_equals #'equals-result
                             'now_hash_code #'hash-code-result)
                     '()
                     #f
                     #'()
                     '()
                     ;; --------------------
                     #'Equatable
                     #'Equatable
                     #'prop:Equatable
                     #'prop:Equatable
                     #'Equatable-ref
                     #'Equatable-ref
                     #t
                     #f
                     null))))

(define-syntax equals-result
  (method-result-maker
   (lambda ()
     (method-result #'(lambda (x) #t) #t 1 "Any" #'() 8))))

(define-syntax hash-code-result
  (method-result-maker
   (lambda ()
     (method-result #'exact-integer? #t 1 "Int" (get-int-static-infos) 4))))

(define (Equatable.now_equals this other recur)
  (equal-recur-internal-method this other recur))

(define (Equatable.now_hash_code this recur)
  (hash-recur-internal-method this recur))

(define (equal-recur-internal-method this other recur)
  ((vector-ref (Equatable-ref this) 0) this other recur))

(define (hash-recur-internal-method this recur)
  ((vector-ref (Equatable-ref this) 1) this recur))

(define (equal-now-recur-internal-method this other recur)
  ((vector-ref (Equatable-ref this) 2) this other recur))

(define (hash-now-recur-internal-method this recur)
  ((vector-ref (Equatable-ref this) 3) this recur))

(define-name-root Equatable
  #:fields
  ([hash Equatable.hash]
   [now_hash Equatable.now_hash]
   identity_hash
   hash_code_combine
   hash_code_combine_unordered))

(define/arity (Equatable.hash v)
  #:static-infos ((#%call-result #,(get-int-static-infos)))
  (equal-always-hash-code v))

(define/arity (Equatable.now_hash v)
  #:static-infos ((#%call-result #,(get-int-static-infos)))
  (equal-hash-code v))

(define/arity (identity_hash v)
  (eq-hash-code v))

(define (check-int who i)
  (unless (exact-integer? i)
    (raise-annotation-failure who i "Int")))

(define/arity hash_code_combine
  (case-lambda
    [() (hash-code-combine)]
    [(a)
     (check-int who a)
     (hash-code-combine a)]
    [(a b)
     (check-int who a)
     (check-int who b)
     (hash-code-combine a b)]
    [lst
     (for ([e (in-list lst)])
       (check-int who e))
     (hash-code-combine* lst)]))

(define/arity hash_code_combine_unordered
  (case-lambda
    [() (hash-code-combine-unordered)]
    [(a)
     (check-int who a)
     (hash-code-combine-unordered a)]
    [(a b)
     (check-int who a)
     (check-int who b)
     (hash-code-combine-unordered a b)]
    [lst
     (for ([e (in-list lst)])
       (check-int who e))
     (hash-code-combine-unordered* lst)]))
