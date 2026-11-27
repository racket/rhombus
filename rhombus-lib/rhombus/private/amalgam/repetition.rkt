#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     enforest/property
                     enforest/operator
                     enforest/property
                     enforest/proc-name
                     enforest/syntax-local
                     "introducer.rkt"
                     "macro-result.rkt"
                     "srcloc.rkt"
                     "origin.rkt"
                     "../version-case.rkt"
                     (for-syntax racket/base))
         racket/treelist
         "enforest.rkt"
         "expression.rkt"
         "static-info.rkt"
         "index-result-key.rkt"
         "indirect-static-info-key.rkt"
         "parse.rkt"
         "name-root-ref.rkt"
         "for-single-valued.rkt")

(provide define-repetition-syntax)
(begin-for-syntax
  (provide  (property-out repetition-prefix-operator)
            (property-out repetition-infix-operator)
            (struct-out repetition-prefix+infix-operator)

            repetition-transformer

            make-expression+repetition
            expression-and-repetition-transformer

            repetition-as-list
            repetition-as-nested-lists
            repetition-as-list/unchecked
            repetition-as-length
            render-repetition

            check-is-repetition

            flatten-repetition
            consume-repetition
            unwrap-repetition

            :repetition
            :repetition-info
            :prefix-op+repetition-use+tail
            :infix-op+repetition-use+tail

            in-repetition-space
            repet-quote

            identifier-repetition-use

            make-repetition-info

            repetition-relative-precedence

            repetition-static-info-lookup
            repetition-extract-static-infos))

(begin-for-syntax
  (define-syntax-class :repetition-info
    (pattern (rep-expr   ; for error reporting
              (~and for-clausess  ; a list of `for` binding-clause sets, outer to inner
                    ;; the length of this list determines the repetition depth
                    (([(iter-id ...) iter-rhs]
                      ...) ; inner layer clauses are in parallel
                     ...)) ; outer layer clauses are nested
              body       ; body to go inside `for`, produces one value
              element-static-infos ; describes the result of `body`
              used-depth:exact-nonnegative-integer))) ; depth of `rep-expr` already consumed, only for error reporting

  (define (make-repetition-info rep-expr for-clausess body element-static-infos used-depth)
    (let ([rep-expr (datum->syntax #f rep-expr)])
      (relocate+reraw
       rep-expr
       #`(#,rep-expr #,for-clausess #,body #,element-static-infos #,used-depth))))

  (define (check-repetition-result form proc)
    (syntax-parse (if (syntax? form) form #'#f)
      [_::repetition-info form]
      [_ (raise-bad-macro-result (proc-name proc) "repetition" form)]))

  (property repetition-prefix-operator prefix-operator)
  (property repetition-infix-operator infix-operator)

  (struct repetition-prefix+infix-operator (prefix infix)
    #:property prop:repetition-prefix-operator (lambda (self) (repetition-prefix+infix-operator-prefix self))
    #:property prop:repetition-infix-operator (lambda (self) (repetition-prefix+infix-operator-infix self)))

  ;; for contexts where a expression-space binding is good enough for a repetition
  (struct expression-and-repetition-transformer (proc)
    #:property prop:expression-prefix-operator (lambda (self)
                                                 (expression-transformer
                                                  (lambda (stx)
                                                    ((expression-and-repetition-transformer-proc self) stx #f))))
    #:property prop:repetition-prefix-operator (lambda (self)
                                                 (repetition-transformer
                                                  (lambda (stx)
                                                    ((expression-and-repetition-transformer-proc self) stx #t)))))

  (define in-repetition-space (make-interned-syntax-introducer/add 'rhombus/repet))
  (define-syntax (repet-quote stx)
    (syntax-case stx ()
      [(_ id) #`(quote-syntax #,((make-interned-syntax-introducer 'rhombus/repet) #'id))]))

  (define (identifier-repetition-use id)
    (make-repetition-info (list id)
                          null
                          id
                          #`((#%indirect-static-info #,id))
                          0))

  (define (identifier-repetition-use/maybe id)
    (when (syntax-local-value* id (lambda (v)
                                    (and (or (expression-prefix-operator-ref v)
                                             (expression-infix-operator-ref v))
                                         (not (expression-repeatable-prefix-operator? v))
                                         v)))
      (raise-syntax-error #f
                          "expression form does not support use as a repetition"
                          id))
    (make-repetition-info (list id)
                          null
                          (relocate id #`(rhombus-expression (group #,id)))
                          (let ([t (syntax-local-value* id (lambda (v) (and (expression-repeatable-prefix-operator? v) v)))])
                            (if (and (expression-repeatable-prefix-operator? t)
                                     (expression-repeatable-prefix-operator-statinfos t))
                                (expression-repeatable-prefix-operator-statinfos t)
                                #`((#%indirect-static-info #,id))))
                          0))

  ;; Form in a repetition context:
  (define-rhombus-enforest
    #:syntax-class :repetition
    #:prefix-more-syntax-class :prefix-op+repetition-use+tail
    #:infix-more-syntax-class :infix-op+repetition-use+tail
    #:desc "repetition"
    #:operator-desc "repetition operator"
    #:parsed-tag #:rhombus/repet
    #:in-space in-repetition-space
    #:prefix-operator-ref repetition-prefix-operator-ref
    #:infix-operator-ref repetition-infix-operator-ref
    #:check-result check-repetition-result
    #:make-identifier-form identifier-repetition-use/maybe
    #:relative-precedence repetition-relative-precedence
    #:name-root-ref name-root-ref/or-expr)

  (define (make-expression+repetition for-clausess for-body element-get-static-infos
                                      #:expr-handler [expr-handler (lambda (stx fail) (fail))]
                                      #:repet-handler [repet-handler (lambda (stx next) (next))])
    (values
     (expression-transformer
      (lambda (stx)
        (expr-handler stx (lambda ()
                            (syntax-parse stx
                              [(self . _)
                               (raise-syntax-error #f
                                                   "cannot use repetition binding as an expression"
                                                   #'self)])))))
     (repetition-transformer
      (lambda (stx)
        (repet-handler stx (lambda ()
                             (syntax-parse stx
                               [(id . tail)
                                (values (make-repetition-info (list #'id)
                                                              for-clausess
                                                              for-body
                                                              (element-get-static-infos)
                                                              0)
                                        #'tail)])))))))

  (define (repetition-transformer proc)
    (repetition-prefix-operator #f '((default . stronger)) 'macro proc))

  (define (repetition-static-info-lookup element-static-infos key)
    (if (identifier? element-static-infos)
        (syntax-local-static-info element-static-infos key)
        (static-info-lookup element-static-infos key)))

  (define (repetition-extract-static-infos element-static-infos)
    (if (identifier? element-static-infos)
        (extract-static-infos element-static-infos)
        element-static-infos)))

(define-for-syntax repetition-as-list
  (case-lambda
    [(ellipses stx depth)
     (repetition-as-list ellipses stx depth 0)]
    [(ellipses stx depth extra-ellipses)
     (syntax-parse stx
       [rep::repetition
        (repetition-as-list (flatten-repetition #'rep.parsed extra-ellipses) depth)]
       [_
        (raise-syntax-error (syntax-e ellipses)
                            "not preceded by a repetition"
                            stx)])]
    [(rep-parsed depth)
     (render-repetition/direct rep-parsed depth 'checked #'for/list)]))

(define-for-syntax (repetition-as-nested-lists rep-parsed depth for-form)
  (cond
    [(depth . > . 1)
     (repetition-as-nested-lists (consume-repetition rep-parsed for-form #'()) (sub1 depth) for-form)]
    [else
     (render-repetition/direct rep-parsed depth 'checked for-form)]))

(define-for-syntax (repetition-as-list/unchecked rep-parsed depth #:origin? [origin? #t])
  (render-repetition/direct rep-parsed depth 'unchecked #'for/list #:origin? origin?))

(define-for-syntax (repetition-as-length ellipses stx)
  (syntax-parse stx
    [rep::repetition
     #:with rep-info::repetition-info #'rep.parsed
     (syntax-parse #'rep-info.for-clausess
       [(([(id) (in-form e)]))
        #:do [(define length-id
                (cond
                  [(free-identifier=? #'in-form #'in-list) #'length]
                  [(free-identifier=? #'in-form #'in-treelist) #'treelist-length]
                  [(free-identifier=? #'in-form #'in-vector) #'vector-length]
                  [else #f]))]
        #:when length-id
        #`(begin
            #,(if (and (identifier? #'rep-info.body)
                       (free-identifier=? #'rep-info.body #'id))
                  (transfer-origin #'rep.parsed #'(void))
                  (render-repetition/direct #'rep.parsed 1 'checked #'for/single-valued))
            (#,length-id e))]
       [_
        #`(length #,(repetition-as-list ellipses #'(group (parsed #:rhombus/repet rep.parsed)) 1))])]))

(define-for-syntax (render-repetition for-form rep-parsed
                                      #:depth [depth 1])
  (render-repetition/direct rep-parsed depth 'checked for-form))

(define-for-syntax (render-repetition/direct rep-parsed depth mode for-form #:origin? [origin? #t])
  (syntax-parse rep-parsed
    [rep-info::repetition-info
     (define want-depth (length (syntax->list #'rep-info.for-clausess)))
     (unless (or (eq? mode 'unchecked)
                 (= depth want-depth))
       (raise-wrong-depth #'rep-info.rep-expr
                          #'rep-info.used-depth
                          want-depth
                          depth))
     (define infos (if (identifier? #'rep-info.element-static-infos)
                       (datum->syntax #f (extract-static-infos #'rep-info.element-static-infos))
                       #'rep-info.element-static-infos))
     (define (add-origin stx)
       (if origin?
           (transfer-origin rep-parsed stx)
           stx))
     (cond
       [(= depth 0)
        (wrap-static-info* (add-origin #'rep-info.body) infos)]
       [else
        (define seq-expr
          (add-origin
           (build-for for-form
                      (insert-clause-separators (syntax->list #'rep-info.for-clausess))
                      #'rep-info.body)))
        (if (static-infos-empty? infos)
            seq-expr
            (wrap-static-info seq-expr #'#%index-result infos))])]))

(define-for-syntax (check-is-repetition rep-parsed)
  (syntax-parse rep-parsed
    [rep-info::repetition-info
     (when (null? (syntax-e #'rep-info.for-clausess))
       (raise-syntax-error #f "not a repetition" (maybe-respan rep-parsed) #f null))]))

(define-for-syntax (flatten-repetition rep-parsed count
                                       #:pack-element [pack-element values]
                                       #:unpack-element [unpack-element values])
  (cond
    [(= 0 count) rep-parsed]
    [else
     (syntax-parse rep-parsed
       [rep-info::repetition-info
        (define for-clausess (syntax->list #'rep-info.for-clausess))
        (when (count . >= . (length for-clausess))
          (raise-wrong-depth #'rep-info.rep-expr
                             #'rep-info.used-depth
                             (length for-clausess)
                             (add1 count)
                             #:at-least? #t))
        (define keep-count (- (length for-clausess) (add1 count)))
        (transfer-origin
         rep-parsed
         (make-repetition-info #'rep-info.rep-expr
                               (let loop ([keep-count keep-count] [for-clausess for-clausess])
                                 (cond
                                   [(zero? keep-count)
                                    #`(([(elem) (in-list (for/list #,(insert-clause-separators for-clausess)
                                                           #,(pack-element (discard-static-infos #'rep-info.body))))]))]
                                   [else
                                    (cons (car for-clausess)
                                          (loop (sub1 keep-count) (cdr for-clausess)))]))
                               (unpack-element #'elem)
                               #'rep-info.element-static-infos
                               (+ (syntax-e #'rep-info.used-depth) count)))])]))

(define-for-syntax (consume-repetition rep-parsed for-form static-infos)
  (syntax-parse rep-parsed
    [rep-info::repetition-info
     (define for-clausess (syntax->list #'rep-info.for-clausess))
     (when (null? for-clausess) (error "bad repetition nesting (internal error)"))
     (define keep-count (- (length for-clausess) 1))
     (transfer-origin
      rep-parsed
      (make-repetition-info #'rep-info.rep-expr
                            (let loop ([keep-count keep-count] [for-clausess for-clausess])
                              (cond
                                [(zero? keep-count)
                                 null]
                                [else
                                 (cons (car for-clausess)
                                       (loop (sub1 keep-count) (cdr for-clausess)))]))
                            (build-for for-form
                                       (insert-clause-separators (list-tail for-clausess keep-count))
                                       #'rep-info.body)
                            #`((#%index-result rep-info.element-static-infos)
                               . #,static-infos)
                            (+ (syntax-e #'rep-info.used-depth) 1)))]))

(define-for-syntax (unwrap-repetition rep-parsed count)
  (cond
    [(= 0 count) rep-parsed]
    [else
     (syntax-parse rep-parsed
       [rep-info::repetition-info
        (define for-clausess (syntax->list #'rep-info.for-clausess))
        (when (count . > . (length for-clausess))
          (raise-wrong-depth #'rep-info.rep-expr
                             #'rep-info.used-depth
                             (length for-clausess)
                             count
                             #:at-least? #t))
        (transfer-origin
         rep-parsed
         (make-repetition-info #'rep-info.rep-expr
                               (list-tail for-clausess count)
                               #'rep-info.body
                               #'rep-info.element-static-infos
                               (+ (syntax-e #'rep-info.used-depth) count)))])]))

;; Optimize `for/list` over `in-list`, etc. We do this while
;; constructing the form, instead of using a `for/list` variant
;; that recognizes clauses, so that other shortcuts can apply,
;; especially for syntax objects. Note that we cannot easily optimize
;; maps and sets this way, since the predicate associated with the
;; map or set might be different than the constructed one.
(define-for-syntax (build-for for-form clauses body)
  (syntax-parse clauses
    [([(id) (in-form e)])
     #:when (and (identifier? body)
                 (free-identifier=? body #'id))
     #:do [(define to-list-id
             (cond
               [(free-identifier=? for-form #'for/list)
                (cond
                  [(free-identifier=? #'in-form #'in-list) #'values]
                  [(free-identifier=? #'in-form #'in-treelist) #'treelist->list]
                  [(free-identifier=? #'in-form #'in-vector) #'vector->list]
                  [else #f])]
               [(free-identifier=? for-form #'for/treelist)
                (cond
                  [(free-identifier=? #'in-form #'in-list) #'list->treelist]
                  [(free-identifier=? #'in-form #'in-treelist) #'values]
                  [(free-identifier=? #'in-form #'in-vector) #'vector->treelist]
                  [else #f])]
               [else #f]))]
     #:when to-list-id
     #`(#,to-list-id e)]
    [_
     #`(#,for-form #,clauses #,(discard-static-infos body))]))

(define-for-syntax (raise-wrong-depth expr used-depth-stx want-depth actual-depth
                                      #:at-least? [at-least? #f])
  (define expected-depth (+ want-depth (syntax-e used-depth-stx)))
  (define adjusted-actual-depth (+ actual-depth (syntax-e used-depth-stx)))
  (cond
    [(and (zero? expected-depth) (positive? adjusted-actual-depth))
     (define details (format "\n  used repetition depth: ~a" adjusted-actual-depth))
     (raise-syntax-error #f "not a repetition" (maybe-respan expr) #f null details)]
    [else
     (define details
       (format "\n  expected: ~a\n  actual: ~a~a"
               expected-depth
               (if at-least? "at least " "")
               adjusted-actual-depth))
     (raise-syntax-error #f "used with wrong repetition depth" expr #f null details)]))

(define-syntax (define-repetition-syntax stx)
  (syntax-parse stx
    [(_ id:identifier rhs)
     #`(define-syntax #,(in-repetition-space #'id)
         rhs)]))

(define-for-syntax (insert-clause-separators clauses-stxs)
  (define (maybe-add-check clauses)
    (meta-if-version-at-least
     "9.0.0.1"
     (if ((length clauses) . > . 1)
         (append clauses
                 (list #'#:on-length-mismatch
                       #'(raise-ellipsis-mismatch)))
         clauses)
     clauses))
  (let loop ([clauses-stxs clauses-stxs])
    (cond
      [(null? clauses-stxs) null]
      [(null? (cdr clauses-stxs)) (maybe-add-check (syntax->list (car clauses-stxs)))]
      [else (append (maybe-add-check (syntax->list (car clauses-stxs)))
                    (list '#:when #t)
                    (loop (cdr clauses-stxs)))])))

(define (raise-ellipsis-mismatch)
  (raise
   (exn:fail:contract "incompatible repetition lengths for ellipsis"
                      (current-continuation-marks))))
