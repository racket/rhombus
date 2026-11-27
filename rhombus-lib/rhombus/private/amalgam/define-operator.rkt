#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/operator
                     "srcloc.rkt")
         "repetition.rkt"
         "compound-repetition.rkt"
         "static-info.rkt"
         "rhombus-primitive.rkt"
         "flonum-key.rkt"
         "fixnum-key.rkt"
         "parse.rkt"
         "order.rkt")

(provide define-prefix
         define-infix
         define-prefixes
         define-infixes)

(define-syntax (define-prefixes stx)
  (syntax-parse stx
    [(_ define-syntaxes (name1 name2)
        prim:identifier
        (~optional (~seq #:order order-id:identifier))
        (~optional (~seq #:precedences precedences-expr))
        (~optional (~seq #:weaker-than (weaker-op ...))
                   #:defaults ([(weaker-op 1) '()]))
        (~optional (~seq #:same-as (same-op ...))
                   #:defaults ([(same-op 1) '()]))
        (~optional (~seq #:same-on-right-as (same-on-right-op ...))
                   #:defaults ([(same-on-right-op 1) '()]))
        (~optional (~seq #:same-on-left-as (same-on-left-op ...))
                   #:defaults ([(same-on-left-op 1) '()]))
        (~optional (~seq #:stronger-than (stronger-op ...))
                   #:defaults ([(stronger-op 1) '()]))
        (~optional (~seq #:static-infos statinfos)
                   #:defaults ([statinfos #'()]))
        (~optional (~seq #:flonum flprim:identifier flonum-statinfos)
                   #:defaults ([flprim #'#f]
                               [flonum-statinfos #'()]))
        (~optional (~seq #:fixnum fxprim:identifier fixnum-statinfos)
                   #:defaults ([fxprim #'#f]
                               [fixnum-statinfos #'()])))
     #`(define-syntaxes (name1 name2)
         (make-expression&repetition-prefix-operator
          (~? (lambda () (order-quote order-id))
              #f)
          (~? precedences-expr
              (lambda ()
                (list (cons (quote-syntax weaker-op)
                            'weaker)
                      ...
                      (cons (quote-syntax same-op)
                            'same)
                      ...
                      (cons (quote-syntax same-on-right-op)
                            'same-on-right)
                      ...
                      (cons (quote-syntax same-on-left-op)
                            'same-on-left)
                      ...
                      (cons (quote-syntax stronger-op)
                            'stronger)
                      ...)))
          'prefix
          #:element-statinfo? #t
          (lambda (form stx)
            #,@(if (syntax-e #'flprim)
                   #`((define flonum? (flonum-statinfo? form)))
                   #`())
            #,@(if (syntax-e #'fxprim)
                   #`((define fixnum? (fixnum-statinfo? form)))
                   #`())
            (wrap-static-info*
             (relocate+reraw (respan (datum->syntax #f (list stx form)))
                             (datum->syntax (quote-syntax here)
                                            (list (relocate-id stx
                                                               #,(if (syntax-e #'flprim)
                                                                     #`(if flonum?
                                                                           (quote-syntax flprim)
                                                                           #,(if (syntax-e #'fxprim)
                                                                                 #`(if fixnum?
                                                                                       (quote-syntax fxprim)
                                                                                       (quote-syntax prim))
                                                                                 #`(quote-syntax prim)))
                                                                     #`(quote-syntax prim)))
                                                  (discard-static-infos form))
                                            #f
                                            stx))
             #,(if (syntax-e #'flprim)
                   #`(if flonum?
                         #`flonum-statinfos
                         #`statinfos)
                   #`#`statinfos)))))]))

(define-syntax (define-infixes stx)
  (syntax-parse stx
    [(_ define-syntaxes (name1 name2)
        prim:identifier
        (~optional (~seq #:order order-id:identifier))
        (~optional (~seq #:precedences precedences-expr))
        (~optional (~seq #:weaker-than (weaker-op ...))
                   #:defaults ([(weaker-op 1) '()]))
        (~optional (~seq #:same-as (same-op ...))
                   #:defaults ([(same-op 1) '()]))
        (~optional (~seq #:same-on-left-as (same-on-left-op ...))
                   #:defaults ([(same-on-left-op 1) '()]))
        (~optional (~seq #:stronger-than (stronger-op ...))
                   #:defaults ([(stronger-op 1) '()]))
        (~optional (~seq #:associate assoc))
        (~optional (~seq #:static-infos statinfos)
                   #:defaults ([statinfos #'()]))
        (~optional (~seq #:merge-static-infos merge-statinfos)
                   #:defaults ([merge-statinfos #'(lambda (l r s) s)]))
        (~optional (~seq #:flonum flprim:identifier flonum-statinfos)
                   #:defaults ([flprim #'#f]
                               [flonum-statinfos #'()]))
        (~optional (~seq #:fixnum fxprim:identifier fixnum-statinfos)
                   #:defaults ([fxprim #'#f]
                               [fixnum-statinfos #'()]))
        (~optional (~seq (~and #:negatable negatable))))
     #`(define-syntaxes (name1 name2)
         (make-expression&repetition-infix-operator
          (~? (lambda () (order-quote order-id))
              #f)
          (~? precedences-expr
              (lambda ()
                (list (cons (quote-syntax weaker-op)
                            'weaker)
                      ...
                      (cons (quote-syntax same-op)
                            'same)
                      ...
                      (cons (quote-syntax same-on-left-op)
                            'same-on-left)
                      ...
                      (cons (quote-syntax stronger-op)
                            'stronger)
                      ...)))
          'infix
          #:element-statinfo? #t
          (lambda (form1 form2 stx #,@(if (attribute negatable)
                                          #`([mode 'normal])
                                          #'()))
            #,@(if (syntax-e #'flprim)
                   #`((define flonum? (and (flonum-statinfo? form1)
                                           (flonum-statinfo? form2))))
                   #`())
            #,@(if (syntax-e #'fxprim)
                   #`((define fixnum? (and (fixnum-statinfo? form1)
                                           (fixnum-statinfo? form2))))
                   #`())
            (wrap-static-info*
             (relocate+reraw (respan (datum->syntax #f (list form1 stx form2)))
                             #:prop-stx stx
                             #,(let ([r #`(datum->syntax (quote-syntax here)
                                                         (list (relocate-id stx
                                                                            #,(if (syntax-e #'flprim)
                                                                                  #`(if flonum?
                                                                                        (quote-syntax flprim)
                                                                                        #,(if (syntax-e #'fxprim)
                                                                                              #`(if fixnum?
                                                                                                    (quote-syntax fxprim)
                                                                                                    (quote-syntax prim))
                                                                                              #`(quote-syntax prim)))
                                                                                  #`(quote-syntax prim)))
                                                               (discard-static-infos form1)
                                                               (discard-static-infos form2))
                                                         #f
                                                         stx)])
                                 (if (attribute negatable)
                                     #`(let ([r #,r])
                                         (if (eq? mode 'invert)
                                             (datum->syntax (quote-syntax here)
                                                            (list (quote-syntax not) r)
                                                            #f)
                                             r))
                                     r)))
             #,(if (syntax-e #'flprim)
                   #`(if flonum?
                         #`flonum-statinfos
                         (merge-statinfos form1 form2 #`statinfos))
                   #`(merge-statinfos form1 form2 #`statinfos))))
          #,(cond
              [(attribute assoc) #'assoc]
              [(attribute order-id)
               (define o (syntax-local-value (in-order-space #'order-id)))
               #`'#,(order-assoc o)]
              [else #''left])))]))

(define-syntax (define-prefix stx)
  (syntax-parse stx
    [(_ (~optional (~seq (~and #:who
                               (~bind [who? #t]))
                         (~optional ext-name:identifier)))
        name:identifier prim:identifier
        spec ...)
     #`(begin
         #,@(if (attribute who?)
                (list #`(void (set-primitive-who! 'prim '(~? ext-name name))))
                '())
         (define-prefixes define-syntaxes (name #,(in-repetition-space #'name))
           prim spec ...))]))

(define-syntax (define-infix stx)
  (syntax-parse stx
    [(_ (~optional (~seq (~and #:who
                               (~bind [who? #t]))
                         (~optional ext-name:identifier)))
        name:identifier prim:identifier
        spec ...)
     #`(begin
         #,@(if (attribute who?)
                (list #`(void (set-primitive-who! 'prim '(~? ext-name name))))
                '())
         (define-infixes define-syntaxes (name #,(in-repetition-space #'name))
           prim spec ...))]))
