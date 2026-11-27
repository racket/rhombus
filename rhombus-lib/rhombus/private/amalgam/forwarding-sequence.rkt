#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     "srcloc.rkt"
                     "use-site.rkt"
                     "id-binding.rkt"
                     "import-check.rkt"
                     "srcloc.rkt"
                     "origin.rkt")
         "syntax-parameter.rkt"
         "static-info.rkt"
         "export-check.rkt"
         "maybe-provide.rkt")

;; The `rhombus-...-forwarding-sequence` forms handle definitions that are
;; only visible to later terms (as created with Rhombus `let`, say,
;; and exposed to here by a `rhombus-forward` wrapper). They also take
;; care of syntax parameters and making nested `import` work through
;; lifting. Forms like `rhombus-nested-forwarding-sequence` extend that
;; to gather `export` information for a nested context.

(provide rhombus-module-forwarding-sequence
         rhombus-block-forwarding-sequence
         rhombus-blocklet-forwarding-sequence
         rhombus-nested-forwarding-sequence
         rhombus-mixed-nested-forwarding-sequence

         ;; wrap `rhombus-forward #:enter` around a sequence of declarations
         ;; to make any bindings among the  declarations visible only
         ;; after the declarations
         rhombus-forward

         (for-syntax expand-forwarding-sequence
                     expand-forwarding-sequence-continue
                     expand-bridge-definition-sequence))

(define-syntax (rhombus-module-forwarding-sequence stx)
  (syntax-parse stx
    [(_ #:wrap-non-string proc . tail)
     ;; the "non-string" part is a shortcut for Scribble
     #`(sequence [(#:module proc) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]
    [(_ . tail)
     #`(sequence [(#:module #f) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]))

(define-syntax (rhombus-block-forwarding-sequence stx)
  (syntax-parse stx
    [(_ #:orig orig . tail)
     #`(sequence [(#:block #f orig) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]))

(define-syntax (rhombus-blocklet-forwarding-sequence stx)
  ;; Used like `rhombus-block-forwarding-sequence`, but where an expression is not
  ;; required at the end
  (syntax-parse stx
    [(_ allow-forward? . tail)
     #`(sequence [(#:blocklet allow-forward?) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]))

(define-syntax (rhombus-nested-forwarding-sequence stx)
  ;; Used for something like `namespace`
  (syntax-parse stx
    [(_ final . tail)
     #`(sequence [(#:nested final) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]))

(define-syntax (rhombus-mixed-nested-forwarding-sequence stx)
  ;; Used for something like `class`, where non-expression, non-definition
  ;; forms are expanded to `(quote-syntax (stop-id . _))` and gathered to
  ;; be passed along to `final`. Exports are also gathered.
  (syntax-parse stx
    [(_ (final . data) stop-id . tail)
     #`(sequence [(#:stop-at (final . data) stop-id ()) base-ctx add-ctx remove-ctx all-ctx #hasheq() #f #f] . tail)]))

(define-syntax (sequence stx)
  (forwarding-sequence-step stx #f syntax-local-context syntax-local-introduce))

;; A step for `sequence` takes a syntax object of the form
;;
;;    (_ sequence-state expr-or-defn ...)
;;
;; and produces one of the following:
;;
;;  * (sequence sequence-state expr-or-defn ...)
;;    to continue
;;
;;  * (begin
;;      expr-or-defn
;;      ...
;;      (sequence sequence-state expr-or-defn ...)
;;    to continue after the handled exprs and defns
;;
;;  * (final ....)
;;    to complete where `final` is provided when constructing
;;    an initial state
;;
;;  * (begin
;;      expr-or-defn
;;      ...
;;      (final ....))
;;
(define-for-syntax (forwarding-sequence-step stx def-ctx get-expand-context local-introduce)
  (let loop ([stx stx] [accum null])
    (syntax-parse stx
      #:literals (quote)
      [(_ [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id])
       (define forms #`(begin #,@(reverse accum)))
       (syntax-parse #'state
         [(#:block-stop-at (final ...) _ accum ...)
          #`(begin
              #,forms
              (final ... #,@(reverse (syntax->list #'(accum ...)))))]
         [(#:stop-at (final ...) _ binds accum ...)
          #`(begin
              #,forms
              (final ... [#:ctx base-ctx remove-ctx] #,(reverse (syntax->list #'binds)) #,@(reverse (syntax->list #'(accum ...)))))]
         [(#:nested (final ...) bind ...)
          #`(begin
              #,forms
              (final ... [#:ctx base-ctx remove-ctx] #,@(reverse (syntax->list #'(bind ...)))))]
         [(#:block #f orig)
          (raise-syntax-error #f "block does not end with an expression" (maybe-respan #'orig))]
         [(#:bridge)
          #`(expanded #,forms stx-params)]
         [(#:module _ prov ...)
          (unless (bound-identifier=? (datum->syntax #'base-ctx 'x)
                                      (datum->syntax #'remove-ctx 'x))
            (register-provide-check #'(base-ctx remove-ctx prov ...)))
          forms]
         [_ forms])]
      [(_ [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] (~and form (quote v)) . forms)
       (loop #'(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms)
             (cons (syntax-parse #'state
                     [(#:module #f . _) #'form]
                     [(#:module wrap . _ ) (if (string? (syntax-e #'v))
                                               #'form
                                               (syntax/loc #'form (wrap form)))]
                     [_ #'form])
                   accum))]
      [(_ [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] form . forms)
       (define exp-form (syntax-parse #'form
                          #:literals (module module*)
                          [(module . _) #'form]
                          [(module* . _) #'form]
                          [_
                           (with-syntax-error-respan
                             (with-continuation-mark
                                 syntax-parameters-key #'stx-params
                                 (local-expand #'form
                                               (get-expand-context)
                                               (list #'rhombus-forward
                                                     #'define-values
                                                     #'define-syntaxes
                                                     #'define-syntax-parameter
                                                     #'with-syntax-parameters
                                                     ;; etc.
                                                     #'begin
                                                     #'provide
                                                     #'#%require
                                                     #'#%declare
                                                     #'begin-for-syntax)
                                               def-ctx)))]))
       (define (need-end-expr state) (syntax-parse state
                                       [(#:block #t orig) #'(#:block #f orig)]
                                       [_ state]))
       (define (saw-end-expr state) (syntax-parse state
                                      [(#:block #f orig) #'(#:block #t orig)]
                                      [_ state]))
       (syntax-parse exp-form
         #:literals (begin define-values define-syntaxes rhombus-forward #%require provide #%provide quote-syntax
                           define-syntax-parameter with-syntax-parameters #%plain-app void)
         [((~and tag rhombus-forward) . _)
          (syntax-parse exp-form
            [(_ #:enter sub-form ...)
             (define (not-here) (raise-syntax-error #f "forward-only definition not allowed in this context" (maybe-respan #'form)))
             (syntax-parse #'state
               [(#:blocklet #f) (not-here)]
               [(#:bridge) (not-here)]
               [_ (void)])
             (syntax-parse #'saved
               [#f
                (define intro (let ([intro (syntax-local-make-definition-context-introducer (syntax-e #'tag))])
                                (lambda (stx)
                                  (intro stx 'add))))
                #`(begin
                    #,@(reverse accum)
                    #,(transfer-origin
                       exp-form
                       #`(sequence [state base-ctx #,(intro #'add-ctx) base-ctx #,(intro #'all-ctx) stx-params
                                          ;; new `saved`:
                                          (add-ctx #,(intro #'remove-ctx))
                                          ex-id]
                                   sub-form ...
                                   (rhombus-forward #:pop . #,(intro #'forms)))))]
               [_
                ;; already in `let` mode; this shouldn't happen, but a binder might expand to `let`
                (transfer-origin
                 exp-form
                 #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] sub-form ... . forms))])]
            [(_ #:pop . forms)
             (syntax-parse #'saved
               [(add-ctx remove-ctx)
                #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params #f ex-id] . forms)]
               [_
                (raise-syntax-error #f "bad binding-mode nesting")])]
            [(_ #:suspend let? sub-form ...)
             ;; Used by expansion of `def` to turn off `let` mode, needed when a binder
             ;; used with `let` produces a `def` form, so it's patterns are effectively nested
             (syntax-parse #'saved
               [#f
                ;; no `let` to suspend
                (if (syntax-e #'let?)
                    ;; need to track suspend region for binding `let` cooperation
                    #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id]
                                sub-form ...
                                (rhombus-forward #:resume #t #f)
                                . forms)
                    #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id]
                                sub-form ...
                                . forms))]
               [(saved-add-ctx saved-remove-ctx)
                #`(sequence [state base-ctx saved-add-ctx saved-remove-ctx all-ctx stx-params #f ex-id]
                            sub-form ...
                            (rhombus-forward #:resume let? add-ctx remove-ctx)
                            . forms)])]
            [(_ #:resume _ fwd-add-ctx fwd-remove-ctx)
             (syntax-parse #'saved
               [#f
                #`(sequence [state base-ctx fwd-add-ctx fwd-remove-ctx all-ctx stx-params (add-ctx remove-ctx) ex-id] . forms)])]
            [(_ #:resume _ #f)
             #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params #f ex-id] . forms)]
            [(_ #:maybe-enter sub-form ...)
             (syntax-parse #'(saved forms)
               #:literals (rhombus-forward)
               [(#f ((~and pre (~not (rhombus-forward (~or #:suspend #:resume) . _)))
                     ...
                     (rhombus-forward #:resume #t . _)
                     . post))
                #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params #f ex-id]
                            (rhombus-forward #:enter sub-form ...)
                            . forms)]
               [_
                ;; no suspend to resume or `let` to implement
                #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] sub-form ... . forms)])]
            [(_ #:export new-ex-id (defn ...))
             (syntax-parse #'state
               [(#:module . _) (void)]
               [(#:nested . _) (void)]
               [(#:stop-at . _) (void)]
               [_ (raise-syntax-error #f
                                      "allowed only in modules and namespaces"
                                      #'new-ex-id)])
             (transfer-origin
              exp-form
              #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved new-ex-id]
                          defn ...
                          (rhombus-forward #:end-export ex-id)
                          . forms))]
            [(_ #:end-export old-ex-id)
             #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved old-ex-id]
                         . forms)]
            [(_ #:suspend-export)
             #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params (ex-id . saved) #f]
                         . forms)]
            [(_ #:resume-export)
             (syntax-parse #'saved
               [(ex-id . saved)
                #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id]
                            . forms)]
               [_
                (raise-syntax-error #f "bad export-mode nesting")])])]
         [(define-syntax-parameter key rhs)
          (with-syntax ([stx-params (syntax-parameter-update #'key #'rhs #'stx-params)]
                        [new-state (need-end-expr #'state)])
            #`(sequence [new-state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))]
         [(with-syntax-parameters new-stx-params #:pop)
          #`(sequence [state base-ctx add-ctx remove-ctx all-ctx new-stx-params saved ex-id] . forms)]
         [(with-syntax-parameters new-stx-params form ...)
          (with-syntax ([merged-stx-params (syntax-parameter-merge #'new-stx-params #'stx-params)])
            #`(sequence [state base-ctx add-ctx remove-ctx all-ctx merged-stx-params saved ex-id]
                        form ...
                        (with-syntax-parameters stx-params #:pop)
                        . forms))]
         [(begin form-in ...)
          #:with (form ...) (map (lambda (form)
                                   (transfer-origin exp-form form))
                                 (syntax->list #'(form-in ...)))
          (define seq #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] form ... . forms))
          (if (null? accum)
              seq
              #`(begin #,@(reverse accum) #,seq))]
         [((~and def (~or* define-values define-syntaxes)) (id ...) rhs)
          #:do [(when (eq? (syntax-e #'def) 'define-values)
                  (syntax-parse #'state
                    [(#:bridge)
                     (raise-syntax-error #f "variable definitions not allowed in this context" (maybe-respan #'form))]
                    [_ (void)]))
                (define sub (let ([sub (make-syntax-delta-introducer #'remove-ctx #'base-ctx)])
                              (lambda (stx) (sub stx 'remove))))
                (define add (let ([add (make-syntax-delta-introducer #'add-ctx #'base-ctx)])
                              (lambda (stx) (add stx 'add))))
                (define suball (let ([sub (make-syntax-delta-introducer #'all-ctx #'base-ctx)])
                                 (lambda (stx) (sub stx 'remove))))
                (define intro (lambda (stx)
                                (when (or
                                       ;; `def` after `let`:
                                       (and (identifier-binding stx)
                                            (identifier-distinct-binding stx (sub stx)))
                                       ;; `let` after `def`:
                                       (and (let ([ph (syntax-local-phase-level)]
                                                  [stx (syntax-local-identifier-as-binding
                                                        (local-introduce stx))])
                                              (identifier-binding (suball stx) ph #t #t))
                                            (not (bound-identifier=? stx (add stx)))))
                                  (raise-syntax-error #f "duplicate definition" (maybe-respan stx)))
                                (sub (add stx))))]
          #:with (new-id ...) (map intro (syntax->list #'(id ...)))
          #:with new-state (need-end-expr #'state)
          #`(begin
              #,@(reverse accum)
              #,(datum->syntax exp-form
                               (syntax-e #`(def (new-id ...)
                                             #,(if (eq? (syntax-e #'def) 'define-syntaxes)
                                                   (if (eqv? 0 (hash-count (syntax-e #'stx-params)))
                                                       #'rhs
                                                       #`(with-continuation-mark
                                                           syntax-parameters-key (quote-syntax stx-params)
                                                           rhs))
                                                   #`(with-syntax-parameters stx-params
                                                       #,(discard-static-infos #'rhs)))))
                               exp-form
                               exp-form)
              (sequence [new-state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id]
                        #,@(if (syntax-e #'ex-id)
                               #'((maybe-provide-id ex-id new-id ...))
                               null)
                        . forms))]
         [(#%require req ...)
          #:with new-state (need-end-expr #'state)
          (define sub (let ([sub (make-syntax-delta-introducer #'remove-ctx #'base-ctx)])
                        (lambda (stx) (sub stx 'remove))))
          (define add (let ([add (make-syntax-delta-introducer #'add-ctx #'base-ctx)])
                        (lambda (stx) (add stx 'add))))
          (define intro (lambda (stx) (sub (add stx))))
          (define check? (not (bound-identifier=? (datum->syntax #'base-ctx 'x)
                                                  (datum->syntax #'remove-ctx 'x))))
          (define reqs
            (for/list ([req (in-list (cdr (syntax->list exp-form)))])
              (when check?
                (check-require-bindings req sub))
              (syntax-parse req
                #:datum-literals (portal)
                [((~and tag portal) id content) #`(tag #,(intro #'id) content)]
                [_ (intro req)])))
          (define provides
            (if (syntax-e #'ex-id)
                #`((maybe-provide-req ex-id #,@reqs))
                null))
          (define next
            #`(sequence [new-state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] #,@provides . forms))
          (syntax-parse #'new-state
            [((~or* #:block #:blocklet #:block-stop-at) . _)
             (for ([req (in-list reqs)])
               ;; unlike normal `require`, `syntax-local-lift-require` doesn't remove
               ;; use-site scopes, so we have to do that ourselves here
               (syntax-local-lift-require (remove-use-site-scopes (local-introduce req)) #'use #f))
             next]
            [_
             #`(begin
                 #,(syntax-track-origin #`(#%require #,@reqs) exp-form #'none)
                 #,next)])]
         [(provide prov ...)
          (define rev-prov (reverse (syntax->list #'(prov ...))))
          #`(begin
              #,@(reverse accum)
              #,@(syntax-parse #'state
                   [((~and tag #:module) head . tail)
                    (define new-state #`(tag head #,@rev-prov . tail))
                    (list
                     exp-form
                     #`(sequence [#,new-state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))]
                   [_
                    (define new-state
                      (syntax-parse #'state
                        [(#:stop-at head stop-id binds-tail . tail)
                         #`(#:stop-at head stop-id (#,@rev-prov . binds-tail) . tail)]
                        [[tag head . tail]
                         #`(tag head #,@rev-prov . tail)]))
                    (list #`(sequence [#,new-state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))]))]
         [(#%provide . _)
          (raise-syntax-error #f "shouldn't happen" exp-form)]
         [(quote-syntax (~and keep (id:identifier . _)) #:local)
          #:do [(define next
                  (syntax-parse #'state
                    [(#:block-stop-at head stop-id . tail)
                     (free-identifier=? #'id #'stop-id)
                     (syntax-track-origin
                      #`(begin
                          #,@(reverse accum)
                          (sequence [(#:block-stop-at head stop-id [keep stx-params] . tail)
                                     base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))
                      exp-form
                      #'none)]
                    [(#:stop-at head stop-id binds . tail)
                     (free-identifier=? #'id #'stop-id)
                     (syntax-track-origin
                      #`(begin
                          #,@(reverse accum)
                          (sequence [(#:stop-at head stop-id binds [keep stx-params] . tail)
                                     base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))
                      exp-form
                      #'none)]
                    [_ #f]))]
          #:when next
          next]
         [(#%plain-app void)
          #:when (syntax-parse #'state
                   [(#:bridge) #t]
                   [_ #f])
          #`(sequence [state base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms)]
         [_ #`(begin
                #,@(reverse accum)
                #,(syntax-parse exp-form
                    #:literals (#%declare begin-for-syntax module module*)
                    [((~or* #%declare begin-for-syntax module module*) . _)
                     exp-form]
                    [_
                     (syntax-parse #'state
                       [(#:bridge) (raise-syntax-error #f "expressions not allowed in this context" (maybe-respan exp-form))]
                       [_ (void)])
                     (let ([exp-form
                            (cond
                              [(zero? (hash-count (syntax-e #'stx-params)))
                               exp-form]
                              [else #`(#%expression
                                       (with-syntax-parameters stx-params #,(discard-static-infos exp-form)))])])
                       (syntax-parse #'state
                         [(#:module #f . _) exp-form]
                         [(#:module wrap . _) (quasisyntax/loc exp-form (wrap #,exp-form))]
                         [_ exp-form]))])
                (sequence [#,(saw-end-expr #'state) base-ctx add-ctx remove-ctx all-ctx stx-params saved ex-id] . forms))])])))

(define-syntax (rhombus-forward stx)
  (syntax-parse stx
    [(_ #:suspend _ . forms)
     #`(begin . forms)]
    [(_ #:maybe-enter . forms)
     #`(begin . forms)]
    [(_ #:export new-ex-id . _)
     (raise-syntax-error #f
                         "allowed only in modules and namespaces"
                         #'new-ex-id)]
    [_
     (raise-syntax-error #f
                         "should not get expanded"
                         stx)]))

(define-for-syntax (expand-forwarding-sequence bodys accum-scopes stx-params local-introduce expr-k done-k)
  (expand-forwarding-sequence-continue
   #`[;; state:
      [(#:block-stop-at (expanded) expanded-accum) base-ctx add-ctx remove-ctx all-ctx #,stx-params #f #f]
      ;; bodys:
      (#,@bodys (quote-syntax (expanded-accum . #,accum-scopes) #:local))
      ;; expand-context:
      #,(list (gensym 'expand))
      ;; origins:
      #f]
   local-introduce
   ;; should lead to `expand-forwarding-sequence-continue`:
   expr-k
   ;; back to regularly scheduled expansion:
   done-k))

(define-for-syntax (expand-forwarding-sequence-continue all-state local-introduce expr-k done-k)
  (syntax-parse all-state
    [[state bodys expand-context origins]
     (define step-stx (forwarding-sequence-step #`(sequence state . bodys)
                                                #f (lambda () (syntax->datum #'expand-context))
                                                local-introduce))
     (define-values (s-bodys s-form)
       (syntax-parse step-stx
         #:literals (begin)
         [(begin s-body ... s-form)
          (values (map (lambda (stx)
                         (transfer-origin #'origins stx))
                       (syntax->list #'(s-body ...)))
                  #'s-form)]
         [_
          (values null step-stx)]))
     (syntax-parse s-form
       #:literals (expanded)
       [(expanded [(-expanded-accum . accum-scopes) stx-params])
        (done-k s-bodys #'accum-scopes #'stx-params)]
       [(_ state . bodys)
        (define new-all-state #`[state bodys expand-context #,(transfer-origin s-form #'origins)])
        (if (null? s-bodys)
            (expand-forwarding-sequence-continue new-all-state local-introduce expr-k done-k)
            ;; should lead to `expand-forwarding-sequence-continue`:
            (expr-k s-bodys new-all-state))])]))

(define-for-syntax (expand-bridge-definition-sequence defs def-ctx expand-context params-box track-box)
  (define seq #`(sequence [(#:bridge) base-ctx add-ctx remove-ctx all-ctx #,(unbox params-box) #f #f] #,defs))
  (define (eval forms stx-params)
    (set-box! params-box stx-params)
    (syntax-parse forms
      #:literals (define-syntaxes)
      [((~and def ((~and def-id define-syntaxes) ids rhs)) ...)
       (for ([ids (in-list (syntax->list #'(ids ...)))]
             [rhs (in-list (syntax->list #'(rhs ...)))]
             [def (in-list (syntax->list #'(def ...)))]
             [def-id (in-list (syntax->list #'(def-id ...)))])
         (with-continuation-mark
             syntax-parameters-key stx-params
             (syntax-local-bind-syntaxes (syntax->list ids)
                                         rhs
                                         def-ctx))
         (let* ([track (unbox track-box)]
                [track (syntax-track-origin track def def-id)]
                [track (let ([new-ids (map (lambda (id)
                                             (syntax-local-introduce
                                              (internal-definition-context-introduce def-ctx id 'add)))
                                           (syntax->list ids))])
                         (syntax-property track
                                          'disappeared-binding
                                          (cons new-ids
                                                (or (syntax-property track 'disappeared-binding) '()))))])
           (set-box! track-box track)))]))
  (let loop ([seq seq])
    (define s (forwarding-sequence-step seq def-ctx (lambda () expand-context) (lambda (stx) stx)))
    (syntax-parse s
      #:literals (expanded begin define-syntaxes sequence)
      [(expanded (begin . forms) stx-params)
       (eval #'forms #'stx-params)]
      [(begin (define-syntaxes ids rhs)
              ...
              (~and seq (sequence [(#:bridge) _ _ _ _ stx-params #f #f] . _)))
       (eval #'((define-syntaxes ids rhs) ...) #'stx-params)
       (loop #'seq)]
      [(sequence . _)
       (loop s)]
      [_
       (raise-syntax-error #f
                           "internal error: unexpected definition-sequence form"
                           s)])))

;; sentinels for `expand-forwarding-sequence`
(define-syntax expanded #f)
(define-syntax expanded-accum #f)
