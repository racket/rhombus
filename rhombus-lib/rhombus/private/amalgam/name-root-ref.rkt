#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     syntax/parse/pre
                     racket/symbol
                     (prefix-in enforest: enforest/name-root)
                     enforest/syntax-local
                     shrubbery/property
                     shrubbery/print
                     "srcloc.rkt"
                     "id-binding.rkt"
                     "extension-rename-transformer.rkt"
                     "origin.rkt")
         "name-root-space.rkt")

;; convert a hierarchical layer implemented as portal syntax to a name-root

(provide (for-syntax name-root-ref
                     name-root-ref/maybe
                     name-root-ref/or-expr
                     name-root-ref/no-resolve
                     make-name-root-ref
                     import-root-ref
                     extensible-name-root
                     portal-syntax->lookup
                     portal-syntax->import
                     portal-syntax->extends
                     name-root-all-out
                     dotted-binding-id))

(begin-for-syntax
  (define (build-name prefix field-id #:ctx [ctx prefix])
    (add-origin
     (syntax-local-introduce (in-name-root-space prefix))
     (datum->syntax ctx
                    (string->symbol
                     (string-append (symbol->immutable-string (syntax-e prefix))
                                    "."
                                    (symbol->immutable-string (syntax-e field-id))))
                    field-id
                    field-id)))

  (struct search-step (get prefix extends dots)
    #:authentic))

;; * `binding-ref` as non-#f means that we're parsing a binding, so we
;;    want to follow namespaces, but a tail non-bound name is one to
;;    be bound (so don't complain if it's not bound). This path is
;;    also used for exports.
;; * `non-portal-ref` as non-#f is similar. but for imports; we want to build
;;    a "dotted" form.
(define-for-syntax (make-name-root-ref #:binding-ref [binding-ref #f] ;; see above
                                       #:non-portal-ref [non-portal-ref #f] ;; see above
                                       #:binding-extension-combine [binding-extension-combine (lambda (prefix prefixes dots field-id id) id)]
                                       #:dot-name-construction [dot-name-construction (lambda (names id) id)]
                                       #:quiet-fail? [quiet-fail? #f]
                                       #:fallback-to-expr? [fallback-to-expr? #f]
                                       #:resolve-alias-target? [resolve-alias-target? #t])
  (lambda (v)
    (define (make self-id get)
      (enforest:name-root
       (lambda (in-space stxes)
         ;; This search loop lets us traverse A.B.C.D to
         ;; keep going as long as there are namespace bindings,
         ;; but back up if we don't find a binding in the space
         ;; indicated by `in-space`
         (define-values (head init-dot)
           (syntax-parse stxes
             [(form-id dot . _) (values #'form-id #'dot)]))
         (let loop ([stxes stxes]
                    [steps
                     ;; reverse order search path:
                     (list
                      (search-step get #f null null)
                      (search-step #f head (list head) (list init-dot)))]
                    [rev-dot-names (list head)]
                    [extends null]
                    [dots null])
           (define (next form-id field-id field-op-parens what tail)
             (define binding-end? (and binding-ref
                                       (syntax-parse tail
                                         #:datum-literals (op parens |.|)
                                         [((op |.|) . _) #f]
                                         [_ #t])))
             (define (get-id in-id-space ns? fail-ok?)
               (or (for/or ([step (in-list (reverse steps))])
                     (define get (search-step-get step))
                     (define prefix (search-step-prefix step))
                     (cond
                       [(not get)
                        (define name (build-name prefix field-id))
                        (and (identifier-binding* (in-id-space name))
                             (dot-name-construction
                              (reverse (cons field-id rev-dot-names))
                              (relocate-field form-id field-id name field-op-parens)))]
                       [else
                        (define sub-id (if prefix
                                           (build-name prefix field-id)
                                           field-id))
                        (let ([id (get #f what sub-id in-id-space fallback-to-expr?)])
                          (and id
                               (or ns?
                                   (not binding-end?)
                                   (syntax-local-value* (in-id-space id) binding-ref))
                               (dot-name-construction
                                (reverse (cons field-id rev-dot-names))
                                (relocate-field form-id field-id id field-op-parens))))]))
                   (cond
                     [fail-ok? #f]
                     [(or binding-end?
                          quiet-fail?)
                      (define last-step (car (reverse steps)))
                      (define prefix (search-step-prefix last-step))
                      (define extends (search-step-extends last-step))
                      (define dots (search-step-dots last-step))
                      (dot-name-construction
                       (reverse (cons field-id rev-dot-names))
                       (binding-extension-combine
                        (in-name-root-space prefix)
                        (map in-name-root-space extends)
                        dots
                        field-id
                        (relocate-field form-id
                                        field-id
                                        (build-name prefix field-id #:ctx field-id)
                                        field-op-parens)))]
                     [else
                      ;; try again with the shallowest to report an error
                      (let ([get (search-step-get (car steps))])
                        (get form-id what field-id in-id-space fallback-to-expr?))])))
             ;; keep looking at dots?
             (define-values (more-dots? dot)
               (syntax-parse tail
                 #:datum-literals (op parens group |.|)
                 [((~and dot (op |.|)) _:identifier . _) (values #t #'dot)]
                 [((~and dot (op |.|)) (parens (group target (op _))) . tail) (values #t #'dot)]
                 [_ (values #f #f)]))
             (define ns-id (and more-dots? (get-id in-name-root-space #t #t)))
             (define v (and (or more-dots?
                                non-portal-ref)
                            ns-id
                            (syntax-local-value* (in-name-root-space ns-id) (lambda (v) (and (portal-syntax? v) v)))))
             (cond
               [v
                (portal-syntax->lookup (portal-syntax-content v)
                                       (lambda (self-id next-get)
                                         (if more-dots?
                                             (let ([extends (cons field-id extends)]
                                                   [dots (cons dot dots)])
                                               (loop (cons ns-id tail)
                                                     (cons
                                                      (search-step next-get #f extends dots)
                                                      (for/list ([step (in-list steps)])
                                                        (define get (search-step-get step))
                                                        (define prefix (search-step-prefix step))
                                                        (define extends (search-step-extends step))
                                                        (define dots (search-step-dots step))
                                                        (search-step get
                                                                     (if prefix
                                                                         (build-name prefix field-id)
                                                                         field-id)
                                                                     (cons ns-id
                                                                           extends)
                                                                     (cons dot dots))))
                                                     (cons field-id rev-dot-names)
                                                     extends
                                                     dots))
                                             (values self-id tail))))]
               [non-portal-ref
                (non-portal-ref form-id field-id tail)]
               [else
                (define id (get-id in-space #f #f))
                (values (if (and resolve-alias-target?
                                 id)
                            ;; For an `extension-rename-transformer` that is created for an alias,
                            ;; we directly resolve to the transitive target.  This way, we can
                            ;; skip the `prop:rename-transformer` to avoid 'not-free-identifier=?
                            (let loop ([prev-target id])
                              (define target (extension-rename-transformer-alias-target prev-target))
                              (if target
                                  (loop (syntax-local-introduce target))
                                  prev-target))
                            id)
                        tail)]))
           (syntax-parse stxes
             #:datum-literals (op parens group |.|)
             [(form-id (op |.|) field:identifier . tail)
              (next #'form-id #'field #f "identifier" #'tail)]
             [(form-id (op |.|) (~and op-parens (parens (group (op field)))) . tail)
              (next #'form-id #'field #'op-parens "operator" #'tail)]
             [(form-id (op (~and dot |.|)) . tail)
              (raise-syntax-error #f
                                  "expected an identifier or parentheses after dot"
                                  #'dot)]
             [(form-id . tail)
              (raise-syntax-error #f
                                  "expected a dot after name"
                                  #'form-id)])))))
    (or
     (enforest:name-root-ref v)
     (and
      (portal-syntax? v)
      (portal-syntax->lookup (portal-syntax-content v) make)))))

(define-for-syntax name-root-ref (make-name-root-ref))
(define-for-syntax name-root-ref/maybe (make-name-root-ref #:quiet-fail? #t))
(define-for-syntax name-root-ref/or-expr (make-name-root-ref #:fallback-to-expr? #t))
(define-for-syntax name-root-ref/no-resolve (make-name-root-ref #:quiet-fail? #t
                                                                #:resolve-alias-target? #f))

(define-for-syntax (portal-syntax->lookup portal-stx make [phase 'default])
  (syntax-parse portal-stx
    #:datum-literals (import nspace)
    [([import _ _ _] pre-ctx-s ctx-s)
     (define pre-ctx #'pre-ctx-s)
     (define ctx #'ctx-s)
     (make #f
           (lambda (who-stx what name in-space [fallback-to-expr? #f] [field-phase 0])
             (cond
               [(syntax-e name)
                (define id (datum->syntax ctx
                                          (syntax-e name)
                                          name
                                          name))
                (define pre-id (datum->syntax pre-ctx (syntax-e name)))
                (define (shift id) (if (eqv? field-phase 0) id (syntax-shift-phase-level (- field-phase))))
                (cond
                  [(identifier-distinct-binding* (shift (in-space id)) (shift (in-space pre-id))
                                                 (if (eq? phase 'default)
                                                     (syntax-local-phase-level)
                                                     phase))
                   id]
                  [(identifier-distinct-binding* (shift (in-name-root-space id)) (shift (in-name-root-space pre-id))
                                                 (if (eq? phase 'default)
                                                     (syntax-local-phase-level)
                                                     phase))
                   id]
                  [who-stx
                   (raise-syntax-error #f
                                       (format "no such imported ~a" what)
                                       name)]
                  [else #f])]
               [else #f])))]
    [(nspace self-id _ [key val . rule] ...)
     (define keys (syntax->list #'(key ...)))
     (define vals (syntax->list #'(val ...)))
     (define rules (syntax->list #'(rule ...)))
     (make #'self-id
           (lambda (who-stx what name in-space [fallback-to-expr? #f] [field-phase 0])
             (or (for/or ([key (in-list keys)]
                          [val (in-list vals)]
                          [rule (in-list rules)])
                   (and (eq? (syntax-e key) (syntax-e name))
                        (rule->identifier in-space rule val)))
                 (and fallback-to-expr?
                      (for/or ([key (in-list keys)]
                               [val (in-list vals)]
                               [rule (in-list rules)])
                        (and (eq? (syntax-e key) (syntax-e name))
                             (rule->identifier (lambda (x) x) rule val))))
                 (and who-stx
                      (raise-syntax-error #f
                                          (format "~a not provided by ~a"
                                                  what
                                                  (syntax-e who-stx))
                                          name)))))]
    [_ #f]))

(define-for-syntax (rule->identifier in-space rule val-id)
  (define (target-space? sp x)
    (bound-identifier=? (in-space x)
                        (if sp
                            ((make-interned-syntax-introducer sp) x)
                            x)))
  (let loop ([rule rule])
    (syntax-parse rule
      [() val-id]
      [(#:space ([space space-id] ...) . rest-rule)
       (define x (datum->syntax #f 'x))
       (or (for/or ([sp-stx (in-list (syntax->list #'(space ...)))]
                    [space-id (in-list (syntax->list #'(space-id ...)))])
             (and (target-space? (syntax-e sp-stx) x)
                  (in-space space-id)))
           (loop #'rest-rule))]
      [((~and mode (~or* #:only #:except)) space ...)
       (define x (datum->syntax #f 'x))
       (define match?
         (for/or ([sp-stx (in-list (syntax->list #'(space ...)))])
           (target-space? (syntax-e sp-stx) x)))
       (and (if (eq? (syntax-e #'mode) '#:only)
                 match?
                (not match?))
            val-id)])))

(define-for-syntax (portal-syntax->extends portal-stx)
  (syntax-parse portal-stx
    #:datum-literals (import nspace)
    [(nspace _ extends . _) #'extends]
    [_ #f]))

(define-for-syntax (relocate-field root-id field-id new-field-id field-op-parens)
  (define name
    (datum-intern-literal
     (format "~a.~a"
             (shrubbery-syntax->string root-id)
             (shrubbery-syntax->string (or field-op-parens field-id)))))
  (define op-parens-head (and field-op-parens (car (syntax-e field-op-parens))))
  (add-origins
   (let* ([ids (list (syntax-local-introduce (in-name-root-space root-id)))]
          [ids (if (syntax-original? (syntax-local-introduce field-id))
                   ;; enable arrows, etc., from `new-field-id` based on its binding
                   (cons (syntax-property (datum->syntax new-field-id
                                                         (syntax-e new-field-id)
                                                         field-id
                                                         field-id)
                                          ;; `new-field-id` is non-original, since it's
                                          ;; introduced by expansion, and it may have other
                                          ;; scopes from its definition site:
                                          'original-for-check-syntax
                                          #t)
                         ids)
                   ids)])
     ids)
   (syntax-raw-property
    (datum->syntax new-field-id
                   (syntax-e new-field-id)
                   (span-srcloc root-id (or op-parens-head field-id))
                   (if op-parens-head
                       (syntax-raw-suffix-property
                        field-id
                        (syntax-raw-suffix-property op-parens-head))
                       field-id))
    name)))

(define-for-syntax (name-root-all-out ns-id name space-syms)
  (define v (syntax-local-value* (in-name-root-space ns-id)
                                 (lambda (v) (and (portal-syntax? v) v))))
  (if (not v)
      null
      (portal-syntax->lookup (portal-syntax-content v)
                             (lambda (self-id get)
                               (for/list ([space-sym (in-list space-syms)]
                                          #:do [(define in-space
                                                  (if space-sym
                                                      (make-interned-syntax-introducer space-sym)
                                                      (lambda (x) x)))
                                                (define id (get #f #f name in-space #f))]
                                          #:when (and id
                                                      (if space-sym
                                                          (identifier-distinct-binding* (in-space id 'add)
                                                                                        (in-space id 'remove))
                                                          (identifier-binding* id))))
                                 (cons id space-sym))))))

;; Gets information on a name ref that can be used with `import`
(define-for-syntax (import-root-ref v)
  (and
   (portal-syntax? v)
   (portal-syntax->import (portal-syntax-content v))))

(define-for-syntax (portal-syntax->import portal-stx)
  (syntax-parse portal-stx
    #:datum-literals (nspace import)
    [([import mod-path parsed-r mod-ctx] orig-s ctx-s)
     #`(parsed #,(datum->syntax #'ctx-s (syntax-e #'mod-path)) #,((make-syntax-delta-introducer
                                                                   #'mod-ctx
                                                                   (syntax-local-introduce (datum->syntax #f 'empty)))
                                                                  #'parsed-r
                                                                  'remove))]
    [(nspace . _)
     portal-stx]
    [_ #f]))

;; returns #f of a list of ids for extension roots
(define-for-syntax (extensible-name-root ids [phase (syntax-local-phase-level)])
  (define founds (hasheqv))
  (let loop ([ids ids] [portal-stx #f] [prev-who #f] [root-ids null])
    (define id
      (cond
        [(not portal-stx) (car ids)]
        [else
         (portal-syntax->lookup portal-stx
                                (lambda (self-id get)
                                  (define id (get #f #f (car ids) in-name-root-space #f))
                                  (and id
                                       (relocate-field prev-who (car ids) id #f))))]))
    (define v
      (and id
           (if (eqv? phase (syntax-local-phase-level))
               (syntax-local-value* (in-name-root-space id) (lambda (v)
                                                              (and (portal-syntax? v)
                                                                   v)))
               (let ([stx (identifier-binding-portal-syntax (in-name-root-space id) phase)])
                 (and stx
                      (make-portal-syntax stx))))))
    (cond
      [v
       (set! founds (hash-set founds (length ids) id))
       (cond
         [(null? (cdr ids))
          ;; must be `map` portal syntax to allow extension:
          (syntax-parse (portal-syntax-content v)
            #:datum-literals (nspace)
            [(nspace . _) (cons (in-name-root-space id) root-ids)]
            [_ #f])]
         [else
          (define new-root-ids (cons (in-name-root-space id) root-ids))
          (or (loop (cdr ids) (portal-syntax-content v) id new-root-ids)
              (loop (cons (build-name (car ids) (cadr ids)) (cddr ids)) portal-stx prev-who new-root-ids))])]
      [else
       (define found-id (hash-ref founds (length ids) #f))
       (and found-id
            (pair? (cdr ids))
            (loop (cons (build-name (car ids) (cadr ids)) (cddr ids)) portal-stx prev-who
                  (cons (in-name-root-space found-id) root-ids)))])))

;; Similar to a `make-name-root-ref` search, but more direct where
;; all identifiers in a sequence must be used, and also similar to
;; `extensible-name-root`, but looking for the binding in a namespace
(define-for-syntax (dotted-binding-id ids space-sym)
  (define in-space
    (if space-sym
        (make-interned-syntax-introducer space-sym)
        (lambda (x [mode #f]) x)))
  (let loop ([ids ids] [portal-stx #f] [prev-who #f])
    (define id
      (cond
        [(not portal-stx) (car ids)]
        [else
         (portal-syntax->lookup portal-stx
                                (lambda (self-id get)
                                  (define id (get #f #f (car ids) (if (null? (cdr ids))
                                                                      (lambda (id) (in-space id 'add))
                                                                      in-name-root-space)
                                                  #f))
                                  (and id
                                       (relocate-field prev-who (car ids) id #f))))]))
    (cond
      [(not id) #f]
      [(null? (cdr ids))
       (and (if space-sym
                (identifier-distinct-binding* (in-space id 'add) (in-space id 'remove))
                (identifier-binding* id))
            (in-space id 'remove))]
      [else
       (define v
         (and id
              (syntax-local-value* (in-name-root-space id) (lambda (v)
                                                             (and (portal-syntax? v)
                                                                  v)))))
       (and v
            (or (loop (cdr ids) (portal-syntax-content v) id)
                (loop (cons (build-name (car ids) (cadr ids)) (cddr ids)) portal-stx prev-who)))])))
