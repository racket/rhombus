#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     "group.rkt"
                     "srcloc.rkt"
                     "binder.rkt"
                     "introducer.rkt"
                     "consistent-name.rkt"
                     "entry-point-adjustment.rkt")
         "expression.rkt"
         (only-in "repetition.rkt"
                  in-repetition-space
                  repet-quote
                  repetition-prefix+infix-operator)
         "compound-repetition.rkt"
         "dotted-sequence-parse.rkt"
         "parse.rkt"
         "macro-macro.rkt"
         "definition.rkt"
         "static-info.rkt"
         "parens.rkt"
         (submod "function-parse.rkt" for-build))

;; The `operator` form takes something that looks like a function-style
;; operator definition and generates a combination of a transformer and
;; a function

(provide (for-space rhombus/defn
                    (rename-out
                     [rhombus-operator operator])))

(begin-for-syntax

  (define-syntax-class :not-op
    #:description "non-operator"
    #:datum-literals (op)
    (pattern (~not (op _))))

  (define-syntax-class :not-op-or-block
    #:description "non-operator, non-block"
    #:datum-literals (op block alts)
    (pattern (~not (~or* (op _)
                         (block . _)
                         (alts . _)))))

  (define-splicing-syntax-class :prefix-case
    #:description "prefix operator case"
    #:datum-literals (group)
    (pattern (~seq (_::parens (~and g (group op-name-seq::dotted-operator-or-identifier-sequence arg::not-op)))
                   ret::ret-annotation
                   (tag::block
                    (~var options (:prefix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter (attribute ret.converter)
             #:attr ret-annot-str (attribute ret.annot-str)
             #:attr ret-annot-origins (attribute ret.origins)
             #:with ret-static-infos #'ret.static-infos)
    (pattern (~seq op-name-seq::dotted-operator-or-identifier-sequence arg::not-op-or-block
                   (tag::block
                    (~var options (:prefix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter #f
             #:attr ret-annot-str #f
             #:attr ret-annot-origins null
             #:with ret-static-infos #'()
             #:with g (regroup #'(op-name-seq arg))))

  (define-splicing-syntax-class :infix-case
    #:description "infix operator case"
    #:datum-literals (group)
    (pattern (~seq (_::parens (~and g (group left::not-op op-name-seq::dotted-operator-or-identifier-sequence right::not-op)))
                   ret::ret-annotation
                   (tag::block
                    (~var options (:infix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with assc #'options.assc
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter (attribute ret.converter)
             #:attr ret-annot-str (attribute ret.annot-str)
             #:attr ret-annot-origins (attribute ret.origins)
             #:with ret-static-infos #'ret.static-infos)
    (pattern (~seq left::not-op op-name-seq::dotted-operator-or-identifier-sequence right::not-op-or-block
                   (tag::block
                    (~var options (:infix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with assc #'options.assc
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter #f
             #:attr ret-annot-str #f
             #:attr ret-annot-origins null
             #:with ret-static-infos #'()
             #:with g (regroup #'(left op-name-seq right))))

  (define-splicing-syntax-class :postfix-case
    #:description "postfix operator case"
    #:datum-literals (group)
    (pattern (~seq (_::parens (~and g (group arg::not-op op-name-seq::dotted-operator-or-identifier-sequence)))
                   ret::ret-annotation
                   (tag::block
                    (~var options (:prefix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter (attribute ret.converter)
             #:attr ret-annot-str (attribute ret.annot-str)
             #:attr ret-annot-origins (attribute ret.origins)
             #:with ret-static-infos #'ret.static-infos)
    (pattern (~seq arg::not-op op-name-seq::dotted-operator-or-identifier-sequence
                   (tag::block
                    (~var options (:prefix-operator-options '#f))
                    body ...))
             #:with op-name::dotted-operator-or-identifier #'op-name-seq
             #:with name #'op-name.name
             #:with extends #'op-name.extends
             #:with order #'options.order-name
             #:with prec #'options.prec
             #:with who #'options.who
             #:with unsafe #'options.unsafe
             #:with reflect-name #'options.reflect-name
             #:with rhs #'(tag body ...)
             #:attr ret-converter #f
             #:attr ret-annot-str #f
             #:attr ret-annot-origins null
             #:with ret-static-infos #'()
             #:with g (regroup #'(arg op-name-seq))))

  (define (make-prefix name op-proc unsafe/s order prec static-infos)
    (with-syntax ([op-proc op-proc])
      #`(make-expression&repetition-prefix-operator
         #,(convert-order order)
         #,(convert-prec prec)
         'prefix
         (lambda (right self-stx)
           (wrap-static-info*
            (relocate (span-srcloc self-stx right)
                      (maybe-unsafe
                       (quote-syntax #,unsafe/s)
                       #`(op-proc #,(discard-static-infos right))))
            (quote-syntax #,static-infos))))))

  (define (make-infix name op-proc unsafe/s order prec assc static-infos)
    (with-syntax ([op-proc op-proc])
      #`(make-expression&repetition-infix-operator
         #,(convert-order order)
         #,(convert-prec prec)
         'infix
         (lambda (left right self-stx)
           (wrap-static-info*
            (relocate (span-srcloc left right)
                      (maybe-unsafe
                       (quote-syntax #,unsafe/s)
                       #`(op-proc #,(discard-static-infos left)
                                  #,(discard-static-infos right))))
            (quote-syntax #,static-infos)))
         #,(convert-assc assc order))))

  (define (make-postfix name op-proc unsafe/s order prec static-infos)
    (with-syntax ([op-proc op-proc])
      #`(make-expression&repetition-infix-operator
         #,(convert-order order)
         #,(convert-prec prec)
         'postfix
         (lambda (left self-stx)
           (wrap-static-info*
            (relocate (span-srcloc left self-stx)
                      (maybe-unsafe
                       (quote-syntax #,unsafe/s)
                       #`(op-proc #,(discard-static-infos left))))
            (quote-syntax #,static-infos)))
         'none)))

  (define (maybe-unsafe unsafe/s call)
    (cond
      [(null? (syntax-e unsafe/s)) call]
      [else
       (syntax-parse call
         [(rator rand ...)
          #:with (tmp ...) (generate-temporaries #'(rand ...))
          #`(let ([tmp rand]
                  ...)
              (if (variable-reference-from-unsafe? (#%variable-reference))
                  (#,@unsafe/s tmp ...)
                  (rator tmp ...)))])]))

  (define (parse-binding arg)
    (syntax-parse (regroup #`(#,arg))
      [arg::binding #'arg.parsed]))

  (define stx-or
    (case-lambda
      [(stx) (and (syntax-e stx) stx)]
      [(stx stx2) (if (syntax-e stx) stx stx2)]))

  (define (build-unary-function orig-stx name
                                main-converter main-annot-str main-annot-origins
                                args rhss
                                ret-converters ret-annot-strs ret-annot-origins
                                reflect-names main-who whos
                                has-unsafe? unsafes)
    (define arg-parseds (map parse-binding args))
    (when has-unsafe?
      (for ([arg (in-list args)])
        (check-arg-for-unsafe orig-stx (regroup #`(#,arg)) #f)))
    (define false-stxs (for/list ([a (in-list args)]) #'#f))
    (define false-stxss (for/list ([a (in-list args)]) (list #'#f)))
    (define use-name (stx-or (car reflect-names) name))
    (define-values (proc arity)
      (cond
        [(and (pair? args) (null? (cdr args))
              (not main-converter))
         (build-function no-adjustments '()
                         use-name (stx-or main-who) (stx-or (car whos))
                         (car false-stxss) args arg-parseds (car false-stxss)
                         #'#f #'#f
                         #'#f #'#f
                         (car ret-converters) (car ret-annot-strs) (car ret-annot-origins)
                         (car rhss)
                         orig-stx)]
        [else
         (define main-whos (for/list ([who (in-list whos)]) (stx-or main-who)))
         (build-case-function no-adjustments '()
                              use-name main-whos (map stx-or whos)
                              main-converter main-annot-str main-annot-origins
                              false-stxss (map list args) (map list arg-parseds)
                              false-stxs false-stxs
                              false-stxs false-stxs
                              ret-converters ret-annot-strs ret-annot-origins
                              rhss
                              orig-stx)]))
    (cond
      [has-unsafe?
       #`(values #,proc
                 #,(cond
                     [(and (pair? args) (null? (cdr args)))
                      (build-unsafe-function (car false-stxss) args arg-parseds
                                             #'#f #'#f
                                             (car unsafes)
                                             orig-stx)]
                     [else
                      (build-unsafe-case-function false-stxss (map list args) (map list arg-parseds)
                                                  false-stxs false-stxs
                                                  unsafes
                                                  orig-stx)]))]
      [else
       proc]))

  (define (build-binary-function orig-stx name
                                 main-converter main-annot-str main-annot-origins
                                 lefts rights rhss
                                 ret-converters ret-annot-strs ret-annot-origins
                                 reflect-names main-who whos
                                 has-unsafe? unsafes)
    (define-values (left-parseds right-parseds)
      (for/lists (left-parseds right-parseds) ([left (in-list lefts)]
                                               [right (in-list rights)])
        (values (parse-binding left) (parse-binding right))))
    (when has-unsafe?
      (for ([arg (in-list (append lefts rights))])
        (check-arg-for-unsafe orig-stx (regroup #`(#,arg)) #f)))
    (define false-stxs (for/list ([a (in-list lefts)]) #'#f))
    (define false-stxss (for/list ([a (in-list lefts)]) (list #'#f #'#f)))
    (define use-name (stx-or (car reflect-names) name))
    (define-values (proc arity)
      (cond
        [(and (pair? lefts) (null? (cdr lefts))
              (not main-converter))
         (build-function no-adjustments '()
                         use-name (stx-or main-who) (stx-or (car whos))
                         (car false-stxss)
                         (list (car lefts) (car rights))
                         (list (car left-parseds) (car right-parseds))
                         (car false-stxss)
                         #'#f #'#f
                         #'#f #'#f
                         (car ret-converters) (car ret-annot-strs) (car ret-annot-origins)
                         (car rhss)
                         orig-stx)]
        [else
         (define main-whos (for/list ([who (in-list whos)]) (stx-or main-who)))
         (build-case-function no-adjustments '()
                              use-name main-whos (map stx-or whos)
                              main-converter main-annot-str main-annot-origins
                              false-stxss
                              (map list lefts rights)
                              (map list left-parseds right-parseds)
                              false-stxs false-stxs
                              false-stxs false-stxs
                              ret-converters ret-annot-strs ret-annot-origins
                              rhss
                              orig-stx)]))
    (cond
      [has-unsafe?
       #`(values #,proc
                 #,(cond
                     [(and (pair? lefts) (null? (cdr lefts)))
                      (build-unsafe-function (car false-stxss)
                                             (list (car lefts) (car rights))
                                             (list (car left-parseds) (car right-parseds))
                                             #'#f #'#f
                                             (car unsafes)
                                             orig-stx)]
                     [else
                      (build-unsafe-case-function false-stxss
                                                  (map list lefts rights)
                                                  (map list left-parseds right-parseds)
                                                  false-stxs false-stxs
                                                  unsafes
                                                  orig-stx)]))]
      [else
       proc]))

  (define (add-operator-binders names stxs)
    (let* ([names (map syntax-local-introduce names)]
           [namess (list names
                         (map (make-interned-syntax-introducer/add 'rhombus/repet)
                              names))])
      (for/list ([stx (in-list stxs)])
        (for/foldr ([stx stx])
                   ([names (in-list namess)])
          (add-binders names stx)))))

  (define (generate-prefix stx main-who name names extends args order prec rhss
                           ret-converters ret-annot-strs ret-annot-origins ret-static-infos
                           reflect-names whos unsafes
                           #:main-converter [main-converter #f]
                           #:main-annot-str [main-annot-str #f]
                           #:main-annot-origins [main-annot-origins null])
    (define has-unsafe? (check-consistent-unsafes stx "infix" unsafes))
    (with-syntax ([(op-proc) (generate-temporaries (list name))]
                  [(unsafe-proc ...) (generate-temporaries (if has-unsafe? (list name) null))])
      (add-top-level
       #'(op-proc unsafe-proc ...)
       (append
        (add-operator-binders
         names
         (build-syntax-definitions/maybe-extension
          '(#f rhombus/repet) name extends
          (make-prefix name #'op-proc #'(unsafe-proc ...) order prec ret-static-infos)))
        (list
         #`(define-values (op-proc unsafe-proc ...)
             #,(build-unary-function stx name
                                     main-converter main-annot-str main-annot-origins
                                     args rhss
                                     ret-converters ret-annot-strs ret-annot-origins
                                     reflect-names main-who whos
                                     has-unsafe? unsafes)))))))

  (define (generate-infix stx main-who name names extends lefts rights order prec assc rhss
                          ret-converters ret-annot-strs ret-annot-origins ret-static-infos
                          reflect-names whos unsafes
                          #:main-converter [main-converter #f]
                          #:main-annot-str [main-annot-str #f]
                          #:main-annot-origins [main-annot-origins null])
    (define has-unsafe? (check-consistent-unsafes stx "infix" unsafes))
    (with-syntax ([(op-proc) (generate-temporaries (list name))]
                  [(unsafe-proc ...) (generate-temporaries (if has-unsafe? (list name) null))])
      (add-top-level
       #'(op-proc unsafe-proc ...)
       (append
        (add-operator-binders
         names
         (build-syntax-definitions/maybe-extension
          '(#f rhombus/repet) name extends
          (make-infix name #'op-proc #'(unsafe-proc ...) order prec assc ret-static-infos)))
        (list
         #`(define-values (op-proc unsafe-proc ...)
             #,(build-binary-function stx name
                                      main-converter main-annot-str main-annot-origins
                                      lefts rights rhss
                                      ret-converters ret-annot-strs ret-annot-origins
                                      reflect-names main-who whos
                                      has-unsafe? unsafes)))))))

  (define (generate-postfix stx main-who name names extends args order prec rhss
                            ret-converters ret-annot-strs ret-annot-origins ret-static-infos
                            reflect-names whos unsafes
                            #:main-converter [main-converter #f]
                            #:main-annot-str [main-annot-str #f]
                            #:main-annot-origins [main-annot-origins null])
    (define has-unsafe? (check-consistent-unsafes stx "infix" unsafes))
    (with-syntax ([(op-proc) (generate-temporaries (list name))]
                  [(unsafe-proc ...) (generate-temporaries (if has-unsafe? (list name) null))])
      (add-top-level
       #'(op-proc unsafe-proc ...)
       (append
        (add-operator-binders
         names
         (build-syntax-definitions/maybe-extension
          '(#f rhombus/repet) name extends
          (make-postfix name #'op-proc #'(unsafe-proc ...) order prec ret-static-infos)))
        (list
         #`(define-values (op-proc unsafe-proc ...)
             #,(build-unary-function stx name
                                     main-converter main-annot-str main-annot-origins
                                     args rhss
                                     ret-converters ret-annot-strs ret-annot-origins
                                     reflect-names main-who whos
                                     has-unsafe? unsafes)))))))

  (define (generate-prefix+infix stx
                                 main-who
                                 name names extends
                                 p-args p-order p-prec p-rhss
                                 p-ret-converters p-ret-annot-strs p-ret-annot-origins p-ret-static-infos
                                 p-reflect-names p-whos p-unsafes
                                 i-lefts i-rights i-order i-prec i-assc i-rhss
                                 i-ret-converters i-ret-annot-strs i-ret-annot-origins i-ret-static-infos
                                 i-reflect-names i-whos i-unsafes
                                 #:main-converter [main-converter #f]
                                 #:main-annot-str [main-annot-str #f]
                                 #:main-annot-origins [main-annot-origins null])
    (define p-has-unsafe? (check-consistent-unsafes stx "prefix" p-unsafes))
    (define i-has-unsafe? (check-consistent-unsafes stx "infix" i-unsafes))
    (with-syntax ([(p-op-proc i-op-proc) (generate-temporaries (list name name))]
                  [(p-unsafe-proc ...) (generate-temporaries (if p-has-unsafe? (list name) null))]
                  [(i-unsafe-proc ...) (generate-temporaries (if i-has-unsafe? (list name) null))])
      (add-top-level
       #'(p-op-proc i-op-proc p-unsafe-proc ... i-unsafe-proc ...)
       (append
        (add-operator-binders
         names
         (build-syntax-definitions/maybe-extension
          '(#f rhombus/repet) name extends
          #`(let-values ([(prefix-expr prefix-repet)
                          #,(make-prefix name #'p-op-proc #'(p-unsafe-proc ...) p-order p-prec p-ret-static-infos)]
                         [(infix-expr infix-repet)
                          #,(make-infix name #'i-op-proc #'(i-unsafe-proc ...) i-order i-prec i-assc i-ret-static-infos)])
              (values
               (expression-prefix+infix-operator prefix-expr infix-expr)
               (repetition-prefix+infix-operator prefix-repet infix-repet)))))
        (list
         #`(define-values (p-op-proc p-unsafe-proc ...)
             #,(build-unary-function stx name
                                     main-converter main-annot-str main-annot-origins
                                     p-args p-rhss
                                     p-ret-converters p-ret-annot-strs p-ret-annot-origins
                                     p-reflect-names main-who p-whos
                                     p-has-unsafe? p-unsafes))
         #`(define-values (i-op-proc i-unsafe-proc ...)
             #,(build-binary-function stx name
                                      main-converter main-annot-str main-annot-origins
                                      i-lefts i-rights i-rhss
                                      i-ret-converters i-ret-annot-strs i-ret-annot-origins
                                      i-reflect-names main-who i-whos
                                      i-has-unsafe? i-unsafes)))))))

  (define (generate-prefix+postfix stx
                                   main-who
                                   name names extends
                                   p-args p-order p-prec p-rhss
                                   p-ret-converters p-ret-annot-strs p-ret-annot-origins p-ret-static-infos
                                   p-reflect-names p-whos p-unsafes
                                   a-args a-order a-prec a-rhss
                                   a-ret-converters a-ret-annot-strs a-ret-annot-origins a-ret-static-infos
                                   a-reflect-names a-whos a-unsafes
                                   #:main-converter [main-converter #f]
                                   #:main-annot-str [main-annot-str #f]
                                   #:main-annot-origins [main-annot-origins null])
    (define p-has-unsafe? (check-consistent-unsafes stx "prefix" p-unsafes))
    (define a-has-unsafe? (check-consistent-unsafes stx "postfix" a-unsafes))
    (with-syntax ([(p-op-proc a-op-proc) (generate-temporaries (list name name))]
                  [(p-unsafe-proc ...) (generate-temporaries (if p-has-unsafe? (list name) null))]
                  [(a-unsafe-proc ...) (generate-temporaries (if a-has-unsafe? (list name) null))])
      (add-top-level
       #'(p-op-proc a-op-proc p-unsafe-proc ... a-unsafe-proc ...)
       (append
        (add-operator-binders
         names
         (build-syntax-definitions/maybe-extension
          '(#f rhombus/repet) name extends
          #`(let-values ([(prefix-expr prefix-repet)
                          #,(make-prefix name #'p-op-proc #'(p-unsafe-proc ...) p-order p-prec p-ret-static-infos)]
                         [(infix-expr infix-repet)
                          #,(make-postfix name #'a-op-proc #'(a-unsafe-proc ...) a-order a-prec a-ret-static-infos)])
              (values
               (expression-prefix+infix-operator prefix-expr infix-expr)
               (repetition-prefix+infix-operator prefix-repet infix-repet)))))
        (list
         #`(define-values (p-op-proc p-unsafe-proc ...)
             #,(build-unary-function stx name
                                     main-converter main-annot-str main-annot-origins
                                     p-args p-rhss
                                     p-ret-converters p-ret-annot-strs p-ret-annot-origins
                                     p-reflect-names main-who p-whos
                                     p-has-unsafe? p-unsafes))
         #`(define-values (a-op-proc a-unsafe-proc ...)
             #,(build-unary-function stx name
                                     main-converter main-annot-str main-annot-origins
                                     a-args a-rhss
                                     a-ret-converters a-ret-annot-strs a-ret-annot-origins
                                     a-reflect-names main-who a-whos
                                     a-has-unsafe? a-unsafes)))))))

  (define (add-top-level binds defns)
    (if (eq? 'top-level (syntax-local-context))
        (cons #`(define-syntaxes #,binds (values)) defns)
        defns))

  (define (check-consistent-unsafes stx what unsafes)
    (cond
      [(ormap syntax-e unsafes)
       (unless (andmap syntax-e unsafes)
         (raise-syntax-error #f
                             (format "unsafe ~a case present, but not every ~a case has an unsafe block"
                                     what what)
                             stx
                             (ormap (lambda (unsafe)
                                      (syntax-parse unsafe
                                        [(_ kw . _) #'kw]
                                        [_ #f]))
                                    unsafes)))
       #t]
      [else #f])))

(begin-for-syntax
  (struct opcase (name extends order prec rhs ret-converter ret-annot-str ret-annot-origins ret-static-infos orig-reflect-name reflect-name who unsafe))
  (struct unary-opcase opcase (arg))
  (struct binary-opcase opcase (left right assc)))

;; NOTE postfix case must be before infix case, otherwise something
;; like `(arg some.op) :: Annot` will proceed as an "infix" case.
(define-defn-syntax rhombus-operator
  (definition-transformer
    (lambda (stx name-prefix effect-id)
      (syntax-parse stx
        [(_ p::prefix-case)
         (generate-prefix stx #'#f #'p.name null #'p.extends (list #'p.arg) #'p.order #'p.prec (list #'p.rhs)
                          (list (attribute p.ret-converter))
                          (list (attribute p.ret-annot-str))
                          (list (attribute p.ret-annot-origins))
                          #'p.ret-static-infos
                          (list #'p.reflect-name) (list #'p.who) (list #'p.unsafe))]
        [(_ p::postfix-case)
         (generate-postfix stx #'#f #'p.name null #'p.extends (list #'p.arg) #'p.order #'p.prec (list #'p.rhs)
                           (list (attribute p.ret-converter))
                           (list (attribute p.ret-annot-str))
                           (list (attribute p.ret-annot-origins))
                           #'p.ret-static-infos
                           (list #'p.reflect-name) (list #'p.who) (list #'p.unsafe))]
        [(_ i::infix-case)
         (generate-infix stx #'#f #'i.name null #'i.extends (list #'i.left) (list #'i.right) #'i.order #'i.prec #'i.assc (list #'i.rhs)
                         (list (attribute i.ret-converter))
                         (list (attribute i.ret-annot-str))
                         (list (attribute i.ret-annot-origins))
                         #'i.ret-static-infos
                         (list #'i.reflect-name) (list #'i.who) (list #'i.unsafe))]
        [(_ (_::alts . as))
         (parse-operator-alts stx #'as
                              #f
                              #f #f null #f
                              #'() #'() #'()
                              #'#f #'#f)]
        [(_ main-op-name-seq::dotted-operator-or-identifier-sequence
            main-ret::ret-annotation
            (~optional (_::block (~var options (:all-operator-options '#f))))
            (_::alts . as))
         #:with main-op-name::dotted-operator-or-identifier #'main-op-name-seq
         (parse-operator-alts stx #'as
                              #'main-op-name.name
                              (attribute main-ret.converter)
                              (attribute main-ret.annot-str)
                              (attribute main-ret.origins)
                              #'main-ret.static-infos
                              #'(~? options.order-name ())
                              #'(~? options.prec ())
                              #'(~? options.assc ())
                              #'(~? options.reflect-name #f)
                              #'(~? options.who #f))]))))

(define-for-syntax (parse-operator-alts stx as-stx
                                        main-name
                                        main-ret-converter main-ret-annot-str main-ret-annot-origins main-ret-static-infos
                                        main-order main-prec main-assc
                                        main-reflect-name main-who)
  (define (maybe-static-infos/main ops)
    (or main-ret-static-infos
        (let ([static-infoss (map opcase-ret-static-infos ops)])
          (and (pair? static-infoss)
               (for/fold ([static-infos (car static-infoss)]) ([si (in-list (cdr static-infoss))])
                 (static-infos-or static-infos si))))
        #'()))
  (define-values (all pres ins posts)
    (for/fold ([all '()] [pres '()] [ins '()] [posts '()] [use-main-reflect-name main-reflect-name]
               #:result (values (reverse all) (reverse pres) (reverse ins) (reverse posts)))
              ([a (in-list (syntax->list as-stx))])
      (syntax-parse a
        #:datum-literals (group)
        [(_::block (group p::prefix-case))
         (define opc (unary-opcase #'p.name #'p.extends
                                   #'p.order #'p.prec #'p.rhs
                                   (attribute p.ret-converter)
                                   (attribute p.ret-annot-str)
                                   (attribute p.ret-annot-origins)
                                   #'p.ret-static-infos
                                   #'p.reflect-name (stx-or #'p.reflect-name use-main-reflect-name) #'p.who #'p.unsafe
                                   #'p.arg))
         (values (cons opc all) (cons opc pres) ins posts (stx-or #'p.reflect-name use-main-reflect-name))]
        [(_::block (group p::postfix-case))
         (define opc (unary-opcase #'p.name #'p.extends
                                   #'p.order #'p.prec #'p.rhs
                                   (attribute p.ret-converter)
                                   (attribute p.ret-annot-str)
                                   (attribute p.ret-annot-origins)
                                   #'p.ret-static-infos
                                   #'p.reflect-name (stx-or #'p.reflect-name use-main-reflect-name) #'p.who #'p.unsafe
                                   #'p.arg))
         (values (cons opc all) pres ins (cons opc posts) (stx-or #'p.reflect-name use-main-reflect-name))]
        [(_::block (group i::infix-case))
         (define opc (binary-opcase #'i.name #'i.extends
                                    #'i.order #'i.prec #'i.rhs
                                    (attribute i.ret-converter)
                                    (attribute i.ret-annot-str)
                                    (attribute i.ret-annot-origins)
                                    #'i.ret-static-infos
                                    #'i.reflect-name (stx-or #'i.reflect-name use-main-reflect-name) #'i.who #'i.unsafe
                                    #'i.left #'i.right #'i.assc))
         (values (cons opc all) pres (cons opc ins) posts (stx-or #'p.reflect-name use-main-reflect-name))])))
  (define names (map opcase-name all))
  (check-consistent-name stx
                         (if main-name
                             (cons main-name names)
                             names)
                         #:has-main? (and main-name #t))
  (when (and (pair? ins) (pair? posts))
    (raise-syntax-error #f
                        "combination of infix and postfix cases not allowed"
                        stx))
  (define (check-options opcs main-opcs extract options what)
    (unless (null? opcs)
      (for ([opc (in-list (if (null? (syntax-e main-opcs)) (cdr opcs) opcs))])
        (when (and (syntax-e (extract opc))
                   (not (null? (syntax-e (extract opc)))))
          (raise-syntax-error #f
                              (format "~a option not allowed ~a ~a case"
                                      options
                                      (if (null? (syntax-e main-opcs)) "after first" "in")
                                      what)
                              stx)))))
  (check-options pres main-order opcase-order "operator order" "prefix")
  (check-options pres main-prec opcase-prec "precedence" "prefix")
  (check-options ins main-order opcase-order "operator order" "infix")
  (check-options ins main-prec opcase-prec "precedence" "infix")
  (check-options ins main-assc binary-opcase-assc "associativity" "infix")
  (check-options posts main-order opcase-order "operator order" "postfix")
  (check-options posts main-prec opcase-prec "precedence" "postfix")
  (when (and (null? ins)
             (not (null? (syntax-e main-assc))))
    (raise-syntax-error #f
                        "associativity specified without infix cases"
                        stx
                        main-assc))
  (check-options all (stx-or main-reflect-name #'()) opcase-orig-reflect-name "name" "operator")
  (define (opcase-order/main opc) (if (null? (syntax-e main-order))
                                      (opcase-order opc)
                                      main-order))
  (define (opcase-prec/main opc) (if (null? (syntax-e main-prec))
                                     (opcase-prec opc)
                                     main-prec))
  (define (binary-opcase-assc/main opc) (if (null? (syntax-e main-assc))
                                            (binary-opcase-assc opc)
                                            main-assc))
  (cond
    [(and (null? ins) (null? posts))
     (generate-prefix stx
                      #:main-converter main-ret-converter
                      #:main-annot-str main-ret-annot-str
                      #:main-annot-origins main-ret-annot-origins
                      main-who
                      (or main-name (car names)) (if main-name names (cdr names)) (opcase-extends (car all))
                      (map unary-opcase-arg pres) (opcase-order/main (car pres)) (opcase-prec/main (car pres)) (map opcase-rhs pres)
                      (map opcase-ret-converter pres) (map opcase-ret-annot-str pres) (map opcase-ret-annot-origins pres) (maybe-static-infos/main pres)
                      (map opcase-reflect-name pres) (map opcase-who pres) (map opcase-unsafe pres))]
    [(and (null? pres) (null? posts))
     (generate-infix stx
                     #:main-converter main-ret-converter
                     #:main-annot-str main-ret-annot-str
                     #:main-annot-origins main-ret-annot-origins
                     main-who
                     (or main-name (car names)) (if main-name names (cdr names)) (opcase-extends (car all))
                     (map binary-opcase-left ins) (map binary-opcase-right ins)
                     (opcase-order/main (car ins)) (opcase-prec/main (car ins)) (binary-opcase-assc/main (car ins))
                     (map opcase-rhs ins)
                     (map opcase-ret-converter ins) (map opcase-ret-annot-str ins) (map opcase-ret-annot-origins ins) (maybe-static-infos/main ins)
                     (map opcase-reflect-name ins) (map opcase-who ins) (map opcase-unsafe ins))]
    [(and (null? pres) (null? ins))
     (generate-postfix stx
                       #:main-converter main-ret-converter
                       #:main-annot-str main-ret-annot-str
                       #:main-annot-origins main-ret-annot-origins
                       main-who
                       (or main-name (car names)) (if main-name names (cdr names)) (opcase-extends (car all))
                       (map unary-opcase-arg posts) (opcase-order/main (car posts)) (opcase-prec/main (car posts)) (map opcase-rhs posts)
                       (map opcase-ret-converter posts) (map opcase-ret-annot-str posts) (map opcase-ret-annot-origins posts) (maybe-static-infos/main posts)
                       (map opcase-reflect-name posts) (map opcase-who posts) (map opcase-unsafe posts))]
    [(pair? ins)
     (generate-prefix+infix stx
                            #:main-converter main-ret-converter
                            #:main-annot-str main-ret-annot-str
                            #:main-annot-origins main-ret-annot-origins
                            main-who
                            (or main-name (car names)) (if main-name names (cdr names)) (opcase-extends (car all))
                            (map unary-opcase-arg pres) (opcase-order/main (car pres)) (opcase-prec/main (car pres)) (map opcase-rhs pres)
                            (map opcase-ret-converter pres) (map opcase-ret-annot-str pres) (map opcase-ret-annot-origins pres) (maybe-static-infos/main pres)
                            (map opcase-reflect-name pres) (map opcase-who pres) (map opcase-unsafe pres)
                            (map binary-opcase-left ins) (map binary-opcase-right ins)
                            (opcase-order/main (car ins)) (opcase-prec/main (car ins)) (binary-opcase-assc/main (car ins))
                            (map opcase-rhs ins)
                            (map opcase-ret-converter ins) (map opcase-ret-annot-str ins) (map opcase-ret-annot-origins ins) (maybe-static-infos/main ins)
                            (map opcase-reflect-name ins) (map opcase-who ins) (map opcase-unsafe ins))]
    [else
     (generate-prefix+postfix stx
                              #:main-converter main-ret-converter
                              #:main-annot-str main-ret-annot-str
                              #:main-annot-origins main-ret-annot-origins
                              main-who
                              (or main-name (car names)) (if main-name names (cdr names)) (opcase-extends (car all))
                              (map unary-opcase-arg pres) (opcase-order/main (car pres)) (opcase-prec/main (car pres)) (map opcase-rhs pres)
                              (map opcase-ret-converter pres) (map opcase-ret-annot-str pres) (map opcase-ret-annot-origins pres) (maybe-static-infos/main pres)
                              (map opcase-reflect-name pres) (map opcase-who pres) (map opcase-unsafe pres)
                              (map unary-opcase-arg posts) (opcase-order/main (car posts)) (opcase-prec/main (car posts)) (map opcase-rhs posts)
                              (map opcase-ret-converter posts) (map opcase-ret-annot-str posts) (map opcase-ret-annot-origins posts) (maybe-static-infos/main posts)
                              (map opcase-reflect-name posts) (map opcase-who posts) (map opcase-unsafe posts))]))
