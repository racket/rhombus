#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/name-parse
                     "srcloc.rkt"
                     "statically-str.rkt"
                     "interface-parse.rkt"
                     "class-method-result.rkt")
         racket/treelist
         racket/mutable-treelist
         racket/flonum
         racket/fixnum
         "vector-member.rkt"
         "provide.rkt"
         "expression.rkt"
         "repetition.rkt"
         (submod "annotation.rkt" for-class)
         "parse.rkt"
         (submod "range.rkt" for-container)
         "contains-key.rkt"
         "contains-property.rkt"
         "static-info.rkt"
         (submod "set.rkt" for-container)
         "repetition.rkt"
         "compound-repetition.rkt"
         (only-in "class-desc.rkt" define-class-desc-syntax)
         "is-static.rkt"
         "order.rkt"
         "order-primitive.rkt"
         "info-syntax.rkt")

(provide (for-spaces (rhombus/class
                      rhombus/annot)
                     MembershipTestable)
         (for-spaces (#f
                      rhombus/repet)
                     in))

(module+ in-operator
  (provide (for-syntax :in)))

(define-values (prop:MembershipTestable MembershipTestable? MembershipTestable-ref)
  (make-struct-type-property 'MembershipTestable))

(define-annotation-syntax MembershipTestable
  (identifier-annotation container? ((#%contains general-contains))))
(define (container? v)
  (or (treelist? v)
      (list? v)
      (hash? v)
      (set? v)
      (vector? v)
      (mutable-treelist? v)
      (range? v)
      (flvector? v)
      (fxvector? v)
      (MembershipTestable? v)))

(define-class-desc-syntax MembershipTestable
  (interface-desc-maker
   (lambda ()
     (interface-desc #'()
                     '#(#&contains)
                     #'#(#:abstract)
                     (hasheq 'contains 0)
                     (hasheq 'contains #'contains-result)
                     '()
                     #f
                     #'()
                     '(contains veneer)
                     ;; --------------------
                     #'MembershipTestable
                     #'MembershipTestable
                     #'prop:MembershipTestable
                     #'prop:MembershipTestable
                     #'MembershipTestable-ref
                     #'MembershipTestable-ref
                     #t
                     #f
                     null))))

(define-syntax contains-result
  (method-result-maker
   (lambda ()
     (method-result #'(lambda (x) (boolean? x)) #t 1 "Boolean" #'() 4))))

(define-for-syntax (parse-contains form1 form2 self-stx form2-in
                                   static?
                                   container-static-info
                                   k)
  (define direct-contains-expr (container-static-info #'#%contains))
  (define contains-expr (or direct-contains-expr
                            (if static?
                                (raise-syntax-error #f
                                                    (string-append "specialization not known" statically-str)
                                                    self-stx
                                                    form2-in)
                                #'general-contains)))
  (k contains-expr form1 form2))

(define-for-syntax (build-contains contains-expr form1 form2 mode orig-stxes)
  (relocate+reraw
   (respan (datum->syntax #f orig-stxes))
   (datum->syntax (quote-syntax here)
                  `(,#'let ([a1 ,(discard-static-infos form1)]
                            [a2 ,(discard-static-infos form2)])
                           ,(let ([r (build-info-syntax-call '#%contains contains-expr
                                                             (transfer-static-infos form2 #'a2)
                                                             (transfer-static-infos form1 #'a1))])
                              (if (eq? mode 'invert)
                                  `(not ,r)
                                  r))))))

(begin-for-syntax
  (define-syntax-class :in
    #:description "a membership operator"
    #:opaque
    [pattern ::name
             #:when (free-identifier=? #'name
                                       (expr-quote in))]))

(define-syntax in
  (expression-infix-operator
   (lambda () (order-quote equivalence))
   '()
   'automatic
   (lambda (form1 form2-in self-stx [mode 'normal])
     (define static? (is-static-context? self-stx))
     (define form2 (rhombus-local-expand form2-in))
     (parse-contains
      form1 form2 self-stx form2-in
      static?
      (lambda (key) (syntax-local-static-info form2 key))
      (lambda (contains-expr form1 form2)
        (build-contains contains-expr form1 form2 mode
                        (list form1 self-stx form2-in)))))
   'left))

(define-repetition-syntax in
  (repetition-infix-operator
   (lambda () (order-quote equivalence))
   '()
   'automatic
   (lambda (form1 form2 self-stx [mode 'normal])
     (define static? (is-static-context? self-stx))
     (syntax-parse form2
       [form2-info::repetition-info
        (build-compound-repetition
         self-stx
         (list form1 form2)
         (lambda (form1 form2)
           (parse-contains
            form1 form2 self-stx form2
            static?
            (lambda (key)
              (repetition-static-info-lookup #'form2-info.element-static-infos key))
            (lambda (contains-expr form1 form2)
              (values
               (build-contains contains-expr form1 form2 mode
                               (list form1 self-stx form2))
               #'())))))]))
   'left))

(define contains-who/method 'MembershipTestable.contains)

(define (general-contains v1 v2)
  (cond
    [(treelist? v1)
     (treelist-member? v1 v2 equal-always?)]
    [(list? v1)
     (and (member v2 v1 equal-always?) #t)]
    [(hash? v1)
     (hash-has-key? v1 v2)]
    [(set? v1)
     (hash-has-key? (set-ht v1) v2)]
    [(vector? v1)
     (and (vector-member v2 v1 equal-always?) #t)]
    [(mutable-treelist? v1)
     (mutable-treelist-member? v1 v2 equal-always?)]
    [(range? v1)
     (range-contains? v1 v2)]
    [(flvector? v1)
     (and (flonum? v2)
          (for/or ([fl (in-flvector v1)])
            (fl= fl v2)))]
    [(fxvector? v1)
     (and (fixnum? v2)
          (for/or ([fx (in-fxvector v1)])
            (fx= fx v2)))]
    [else
     (define in1 (contains-ref v1 #f))
     (unless in1
       (raise-annotation-failure contains-who/method v1 "MembershipTestable"))
     (in1 v1 v2)]))
