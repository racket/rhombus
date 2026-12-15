#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax (except-in racket/base println) ; differs at phase 0
                     ; for `default-pretty`
                     )
         racket/symbol
         racket/keyword
         racket/mutability
         racket/treelist
         racket/mutable-treelist
         racket/flonum
         racket/fixnum
         (only-in racket/private/for
                  stream?
                  stream-empty?)
         shrubbery/write
         "../version-case.rkt"
         "provide.rkt"
         (submod "set.rkt" for-print)
         (submod "map-maybe.rkt" for-print)
         "printer-property.rkt"
         "define-arity.rkt"
         "annotation-failure.rkt"
         "print-desc.rkt"
         "key-comp-property.rkt"
         "enum.rkt"
         "syntax-wrap.rkt"
         "realm.rkt")

(meta-if-version-at-least
 "9.0.0.10"
 (require file/private/convertible)
 (define (convertible? v) #f))

(meta-if-version-at-least
 "9.1.0.12"
 (require (only-in '#%foreign ffi2-ptr?))
 (define (ffi2-ptr? v) #f))

(provide (for-spaces (#f
                      rhombus/statinfo)
                     (rename-out
                      [rhombus-print print])
                     println
                     show
                     showln)
         (for-spaces (rhombus/annot
                      rhombus/namespace)
                     PrintMode))

(module+ redirect
  (provide (struct-out racket-print-redirect)))

(module+ for-class
  (provide prop:print-field-shapes))

(module+ for-string
  (provide (rename-out [do-print print]
                       [do-display display])))

(module+ for-runtime
  (provide (rename-out [do-print print])))

(module+ for-port
  (provide do-print*
           default-pretty))

(module+ for-printable
  (provide pretty
           check-output-port
           check-mode))

(module+ for-exn
  (provide set-get-exn-name!))

(define-values (prop:print-field-shapes print-field-shapes? print-field-shapes-ref)
  (make-struct-type-property 'print-field-shapes))

(define default-pretty
  (let-syntax ([ct-gensym (lambda (stx)
                            (datum->syntax stx `(quote ,(gensym 'default-pretty))))])
    (ct-gensym)))

(define (check-output-port who op)
  (unless (output-port? op)
    (raise-annotation-failure who op "Port.Output")))

(define-simple-symbol-enum PrintMode
  text
  expr)

(define (check-mode who mode)
  (unless (PrintMode? mode)
    (raise-annotation-failure who mode "PrintMode")))

(define (do-print* who vs op mode pretty?)
  (check-output-port who op)
  (check-mode who mode)
  (cond
    [(null? vs) (void)]
    [(null? (cdr vs)) (do-print (car vs) op mode pretty?)]
    [else
     (define sep (cond
                   [(eq? pretty? default-pretty)
                    (if (current-print-as-pretty)
                        "\n"
                        " ")]
                   [pretty? "\n"]
                   [else " "]))
     (for/fold ([first? #true]) ([v (in-list vs)])
       (unless first? (display sep op))
       (do-print v op mode pretty?)
       #f)
     (void)]))

(define/arity #:name print (rhombus-print #:out [op (current-output-port)]
                                          #:mode [mode 'text]
                                          #:pretty [pretty? default-pretty]
                                          . vs)
  (do-print* who vs op mode pretty?))

(define/arity (println #:out [op (current-output-port)]
                       #:mode [mode 'text]
                       #:pretty [pretty? default-pretty]
                       . vs)
  (do-print* who vs op mode pretty?)
  (newline op))

(define/arity (show #:out [op (current-output-port)]
                    #:pretty [pretty? default-pretty]
                    . vs)
  (do-print* who vs op 'expr pretty?))

(define/arity (showln #:out [op (current-output-port)]
                      #:pretty [pretty? default-pretty]
                      . vs)
  (do-print* who vs op 'expr pretty?)
  (newline op))

(define (do-display v op)
  (do-print v op 'text))

;; Fast path for simple printing: either call `display`, `write`,
;; or `other` once, or return results of multiple calls through `concat`
(define (maybe-print-immediate v display write concat other mode op)
  (define (display?) (eq? mode 'text))
  (cond
    [(flonum? v)
     (cond
       [(eqv? v +inf.0) (display "#inf" op)]
       [(eqv? v -inf.0) (display "#neginf" op)]
       [(eqv? v +nan.0) (display "#nan" op)]
       [else (write v op)])]
    [(or (string? v)
         (bytes? v))
     (cond
       [(display?) (display v op)]
       ;; only print immutable (byte) strings as literals
       [(immutable? v) (write v op)]
       [else (other v mode op)])]
    [(char? v)
     (cond
       [(display?)
        (display v op)]
       [else
        (concat
         (display "Char" op)
         (write (string v) op))])]
    [(exact-integer? v)
     (write v op)]
    [(and (rational? v) (exact? v))
     (write v op)]
    [(boolean? v)
     (display (if v "#true" "#false") op)]
    [(void? v)
     (display "#void" op)]
    [(path-for-some-system? v)
     (cond
       [(display?)
        (display v op)]
       [else
        (concat
         (cond
           [(path? v)
            (concat
             (display "Path(" op)
             (write (path->string v) op))]
           [(eq? (path-convention-type v) 'unix)
            (concat
             (display "CrossPath.Unix(" op)
             (write (path->bytes v) op))]
           [else
            (concat
             (display "CrossPath.Windows(" op)
             (write (path->bytes v) op))])
         (display ")" op))])]
    [(and (procedure? v)
          (not (or (printer? v)
                   (struct? v)
                   (print-field-shapes? v))))
     (define kind (cond
                    [(continuation? v) "continuation"]
                    [(parameter? v) "context-parameter"]
                    [else "function"]))
     (define name (object-name v))
     (concat
      (display "#<" op)
      (cond
        [name
         (concat
          (display kind op)
          (display ":" op)
          (display name op))]
        [else
         (display kind op)])
      (display ">" op))]
    [(symbol? v)
     (cond
       [(display?)
        (display (symbol->immutable-string v) op)]
       [else
        (concat
         (display "#'" op)
         (write-shrubbery* v display write op))])]
    [(keyword? v)
     (cond
       [(display?)
        (display (keyword->immutable-string v) op)]
       [else
        (concat
         (display "#'" op)
         (write-shrubbery* v display write op))])]
    [(and (identifier? v)
          (display?))
     (display (syntax->datum v) op)]
    [(eof-object? v)
     (display "Port.eof" op)]
    [(namespace? v)
     (display "#<evaluator>" op)]
    [(continuation-prompt-tag? v)
     (cond
       [(eq? v (default-continuation-prompt-tag))
        (display "Continuation.PromptTag.default" op)]
       [else
        (define name (object-name v))
        (cond
          [name
           (concat
            (display "Continuation.PromptTag.make(#'" op)
            (write-shrubbery* name display write op)
            (display ")" op))]
          [else
           (display "Continuation.PromptTag.make()" op)])])]
    [(continuation-mark-set? v)
     (display "#<continuation-marks>" op)]
    [else
     (other v mode op)]))

(define (write-shrubbery* v use-display use-write op)
  (cond
    [(and (eq? use-display display)
          (eq? use-write write))
     (write-shrubbery v op)]
    [else
     (define s-op (open-output-string))
     (write-shrubbery v s-op)
     (use-display (get-output-string s-op) op)]))

(define (do-print v op [mode 'expr] [pretty? default-pretty])
  (maybe-print-immediate v display write void
                         (if (eq? pretty? default-pretty)
                             print-other
                             (if pretty?
                                 print-other-pretty
                                 print-other-nonpretty))
                         mode op))

(define (print-other-pretty v mode op)
  (parameterize ([current-print-as-pretty #t])
    (print-other v mode op)))

(define (print-other-nonpretty v mode op)
  (parameterize ([current-print-as-pretty #f])
    (print-other v mode op)))

(define (print-other v mode op)
  (define doc (pretty v mode (make-hasheq)))
  (render-pretty doc op racket-print-redirect))

(define (pretty v mode ht)
  (maybe-print-immediate v pretty-display pretty-write pretty-concat pretty-other mode ht))

(define (pretty-dot lhs rhs)
  (define single-line
    (pretty-concat lhs rhs))
  (cond
    [(current-print-as-pretty)
     (define multi-line
       (pretty-concat lhs
                      (pretty-nest 2 (pretty-concat (pretty-newline) rhs))))
     (pretty-or single-line
                multi-line)]
    [else single-line]))

(define (pretty-other v mode ht)
  (define (display?) (eq? mode 'text))
  (define (print v) (pretty v 'expr ht))
  (define (fresh-ref #:when [when? #t] v thunk)
    (cond
      [when?
       (define v-ref (pretty-ref #f))
       (hash-set! ht v v-ref)
       (set-pretty-ref-doc! v-ref (thunk))
       v-ref]
      [else (thunk)]))
  (cond
    [(hash-ref ht v #f)
     => (lambda (ref) ref)]
    [(struct-type? v)  ; check early no property-based predicate accidentally applies
     (default-print v mode ht)]
    [(printer-ref v #f)
     => (lambda (printer)
          (fresh-ref
           v
           (lambda ()
             (printer v mode
                      (lambda (next-v #:mode [mode 'expr] #:as [as-mode 'print])
                        (define who 'describe_recur)
                        (check-mode who mode)
                        (unless (or (eq? as-mode 'print) (eq? as-mode 'super))
                          (raise-annotation-failure who mode "Any.of(#'print, #'super)"))
                        (cond
                          [(eq? as-mode 'super)
                           (unless (eq? v next-v)
                             (raise-arguments-error* who rhombus-realm
                                                     "value for super mode is not the original object"
                                                     "value" next-v))
                           (PrintDesc (default-struct-print v (lambda (v [mode mode]) (pretty v mode ht))))]
                          [else
                           (PrintDesc (pretty next-v mode ht))]))))))]
    [(convertible? v)
     (fresh-ref
      v
      (lambda ()
        (pretty-special v
                        1
                        'write-special
                        (default-struct-print v (lambda (v [mode mode]) (pretty v mode ht))))))]
    [(or (struct? v)
         (print-field-shapes? v))
     (fresh-ref
      v
      (lambda ()
        (default-struct-print v (lambda (v [mode mode]) (pretty v mode ht)))))]
    ;; (byte) strings at this point are mutable
    ;; refer to `maybe-print-immediate`
    [(or (string? v)
         (bytes? v))
     (fresh-ref
      v
      (lambda ()
        (pretty-dot (pretty-write v)
                    (pretty-text ".copy()"))))]
    [(treelist? v)
     (pretty-listlike
      (pretty-text "[")
      (for/list ([e (in-treelist v)])
        (print e))
      (pretty-text "]"))]
    [(mutable-treelist? v)
     (fresh-ref
      v
      (lambda ()
        (pretty-listlike
         (pretty-text "MutableList[")
         (for/list ([e (in-mutable-treelist v)])
           (print e))
         (pretty-text "]"))))]
    [(list? v)
     (pretty-listlike
      (pretty-text "PairList[")
      (for/list ([e (in-list v)])
        (print e))
      (pretty-text "]"))]
    [(pair? v)
     (pretty-listlike
      (pretty-text "Pair(")
      (list (print (car v))
            (print (cdr v)))
      (pretty-text ")"))]
    [(vector? v)
     (define (print-mutable-array)
       (pretty-listlike
        (pretty-text "Array(")
        (for/list ([e (in-vector v)])
          (print e))
        (pretty-text ")")))
     (if (mutable-vector? v)
         (fresh-ref v print-mutable-array)
         (pretty-dot (print-mutable-array)
                     (pretty-text ".snapshot()")))]
    [(box? v)
     (define (print-mutable-box)
       (pretty-listlike
        (pretty-text "Box(")
        (list (print (unbox v)))
        (pretty-text ")")))
     (if (mutable-box? v)
         (fresh-ref v print-mutable-box)
         (pretty-dot (print-mutable-box)
                     (pretty-text ".snapshot()")))]
    [(hash? v)
     (fresh-ref
      #:when (mutable-hash? v)
      v
      (lambda ()
        (pretty-listlike
         (pretty-text (cond
                        [(mutable-hash? v)
                         (string-append
                          (if (hash-ephemeron? v)
                              "Weak"
                              "")
                          (cond
                            [(hash-eq? v) "MutableMap.by(===){"]
                            [(hash-eqv? v) "MutableMap.by(is_same_number_or_object){"]
                            [(custom-map-ref v #f)
                             => (lambda (cm) (format "MutableMap.by(~a){" (custom-map-name cm)))]
                            [(hash-equal? v) "MutableMap.by(is_now){"]
                            [else "MutableMap{"]))]
                        [(hash-eq? v) "Map.by(===){"]
                        [(custom-map-ref v #f)
                         => (lambda (cm) (format "Map.by(~a){" (custom-map-name cm)))]
                        [(hash-equal? v) "Map.by(is_now){"]
                        [(hash-eqv? v) "Map.by(is_same_number_or_object){"]
                        [else "{"]))
         (for/list ([k+v (in-list (hash->list v #t))])
           (define k (car k+v))
           (define v (cdr k+v))
           (pretty-blocklike (print k) (print v)))
         (pretty-text "}"))))]
    [(set? v)
     (fresh-ref
      #:when (mutable-set? v)
      v
      (lambda ()
        (define ht (set-ht* v))
        (define elems (for/list ([v (in-list (set->list v #t))])
                        (print v)))
        (pretty-listlike
         (pretty-text (cond
                        [(mutable-set? v)
                         (string-append
                          (if (hash-weak? ht)
                              "Weak"
                              "")
                          (cond
                            [(hash-eq? ht) "MutableSet.by(===){"]
                            [(custom-map-ref ht #f)
                             => (lambda (cm) (format "MutableSet.by(~a){" (custom-map-name cm)))]
                            [(hash-equal? ht) "MutableSet.by(is_now){"]
                            [(hash-eqv? ht) "MutableSet.by(is_same_number_or_object){"]
                            [else "MutableSet{"]))]
                        [(hash-eq? ht) "Set.by(===){"]
                        [(custom-map-ref ht #f)
                         => (lambda (cm) (format "Set.by(~a){" (custom-map-name cm)))]
                        [(hash-equal? ht) "Set.by(is_now){"]
                        [(hash-eqv? ht) "Set.by(is_same_number_or_object){"]
                        [(null? elems) "Set{"]
                        [else "{"]))
         elems
         (pretty-text "}"))))]
    [(syntax*? v)
     (define s (syntax->datum (syntax-unwrap v)))
     (define qs
       (cond
         [(and (pair? s) (eq? 'multi (car s)))
          (if (display?)
              s
              (cons 'quotes (cdr s)))]
         [(and (pair? s) (eq? 'group (car s)))
          (if (display?)
              s
              (list 'quotes s))]
         [else (if (display?)
                   s
                   (list 'quotes (list 'group s)))]))
     (define pretty? (current-print-as-pretty))
     (pretty-shrubbery qs
                       #:armor? (not pretty?)
                       #:prefer-multiline? pretty?)]
    [(flvector? v)
     (pretty-listlike
      (pretty-text "flonum.Array(")
      (for/list ([e (in-flvector v)])
        (print e))
      (pretty-text ")"))]
    [(fxvector? v)
     (pretty-listlike
      (pretty-text "fixnum.Array(")
      (for/list ([e (in-fxvector v)])
        (print e))
      (pretty-text ")"))]
    [(weak-box? v)
     (pretty-listlike
      (pretty-text "WeakBox(")
      (list (print (weak-box-value v)))
      (pretty-text ")"))]
    [(ephemeron? v)
     (pretty-listlike
      (pretty-text "Ephemeron(")
      (list (pretty-text "...")
            (print (ephemeron-value v)))
      (pretty-text ")"))]
    [(or (input-port? v)
         (output-port? v))
     (pretty-listlike
      (pretty-text (if (input-port? v)
                       (if (output-port? v)
                           "Port("
                           "Port.Input(")
                       "Port.Output("))
      (let ([n (object-name v)])
        (if n
            (list (print (if (string? n) (string->immutable-string n) n)))
            null))
      (pretty-text ")"))]
    [(map-maybe? v)
     (pretty-dot (print (map-maybe-ht v))
                 (pretty-text ".maybe"))]
    [(stream? v)
     (if (stream-empty? v)
         (pretty-text "Stream.empty")
         (pretty-listlike
          (pretty-text "Stream.cons(")
          (list (pretty-text "..."))
          (pretty-text ")")))]
    [(sequence? v)
     (pretty-listlike
      (pretty-text "Sequence.make(")
      (list (pretty-text "..."))
      (pretty-text ")"))]
    [(ffi2-ptr? v)
     (pretty-text (format "~s" v))]
    [else
     (default-print v mode ht)]))

(define (default-print v mode ht)
  (cond
    [(eq? mode 'text)
     (pretty-display v)]
    [else
     (define rop (open-output-bytes))
     (display "#{" rop)
     (unless (number? v)
       (display "'" rop))
     (racket-print (racket-print-redirect v) rop 1)
     (display "}" rop)
     (pretty-text (get-output-bytes rop))]))

(define get-exn-name (lambda (v) (object-name v)))
(define (set-get-exn-name! proc) (set! get-exn-name proc))

(define (default-struct-print v recur)
  (define vec (struct->vector v
                              ;; arbitary private value
                              get-exn-name))
  (pretty-listlike
   (pretty-concat
    (pretty-write (cond
                    [(srcloc? v) 'Srcloc]
                    [(exn? v) (get-exn-name v)]
                    [else (object-name v)]))
    (pretty-text "("))
   (cond
     [(print-field-shapes-ref v #f)
      => (lambda (shapes)
           (cond
             [(eq? shapes 'opaque)
              (list (pretty-text "...."))]
             [else
              (for/list ([i (in-range 1 (vector-length vec))]
                         [s (in-list shapes)]
                         #:when s)
                (cond
                  [(eq? s 'opaque) (pretty-text "....")]
                  [(keyword? s)
                   (pretty-blocklike (pretty-text (string-append "~" (keyword->immutable-string s)))
                                     (recur (vector-ref vec i)))]
                  [else
                   (recur (vector-ref vec i) 'expr)]))]))]
     [else
      (for/list ([i (in-range 1 (vector-length vec))])
        (define v (vector-ref vec i))
        (if (eq? v get-exn-name)
            (pretty-text "....")
            (recur v 'expr)))])
   (pretty-text ")")))

(define (racket-print v op mode)
  (print v op mode))

(struct racket-print-redirect (val)
  #:authentic
  #:sealed
  #:property prop:custom-write
  (lambda (r op mode)
    (case mode
      [(0 1)
       (racket-print (racket-print-redirect-val r) op mode)]
      [(#f)
       (write (racket-print-redirect-val r) op)]
      [else
       (display (racket-print-redirect-val r) op)])))
