#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require racket/mutability
         racket/treelist
         racket/mutable-treelist
         racket/flonum
         racket/fixnum
         (only-in racket/private/for
                  stream?)
         "pipe-port.rkt"
         "syntax-wrap.rkt"
         (submod "dot.rkt" for-builtin)
         (submod "map.rkt" for-builtin)
         (submod "set.rkt" for-builtin)
         (submod "list.rkt" for-builtin)
         (submod "array.rkt" for-builtin)
         (submod "box.rkt" for-builtin)
         (submod "weak-box.rkt" for-builtin)
         (submod "ephemeron.rkt" for-builtin)
         (submod "syntax-object.rkt" for-builtin)
         (submod "pair.rkt" for-builtin)
         (submod "string.rkt" for-builtin)
         (submod "bytes.rkt" for-builtin)
         (submod "char.rkt" for-builtin)
         (submod "function.rkt" for-builtin)
         (submod "path-object.rkt" for-builtin)
         (submod "srcloc-object.rkt" for-builtin)
         (submod "port.rkt" for-builtin)
         (submod "exn-object.rkt" for-builtin)
         (submod "stream.rkt" for-builtin)
         (submod "flonum-array.rkt" for-builtin)
         (submod "fixnum-array.rkt" for-builtin))

(define (merge ht ht2)
  (if ht
      (if ht2
          (cons ht ht2)
          ht)
      ht2))

(define (builtin->accessor-ref v)
  (cond
    [(hash? v) (if (mutable-hash? v)
                   mutable-map-method-table
                   map-method-table)]
    [(set? v) (if (mutable-set? v)
                  mutable-set-method-table
                  set-method-table)]
    [(treelist? v) treelist-method-table]
    [(list? v) list-method-table]
    [(vector? v) array-method-table]
    [(syntax*? v) (merge (syntax-field-table v)
                         syntax-method-table)]
    [(pair? v) pair-method-table]
    [(string? v) string-method-table]
    [(bytes? v) bytes-method-table]
    [(char? v) char-method-table]
    [(procedure? v) function-method-table]
    [(path? v) path-method-table]
    [(srcloc? v) srcloc-method-table]
    [(exn? v) (get-exn-method-table v)]
    [(input-port? v) (merge
                      (if (port-provides-progress-evts? v)
                          input-progress-port-method-table
                          input-port-method-table)
                      (merge
                       (and (pipe-port? v) pipe-port-method-table)
                       (and (file-stream-port? v) file-stream-port-method-table)))]
    [(output-port? v) (merge
                       (if (string-port? v)
                           output-string-port-method-table
                           (if (port-writes-special? v)
                               output-special-port-method-table
                               output-port-method-table))
                       (merge
                        (and (pipe-port? v) pipe-port-method-table)
                        (and (file-stream-port? v) file-stream-port-method-table)))]
    [(box? v) box-method-table]
    [(mutable-treelist? v) mutable-treelist-method-table]
    [(stream? v) stream-method-table]
    [(flvector? v) flvector-method-table]
    [(fxvector? v) fxvector-method-table]
    [(weak-box? v) weak-box-method-table]
    [(ephemeron? v) ephemeron-method-table]
    [else #f]))

(define (builtin->mutator-ref v)
  (cond
    [(box? v) box-mutator-method-table]
    [else #f]))

(void (set-builtin->accessor-ref! builtin->accessor-ref))
(void (set-builtin->mutator-ref! builtin->mutator-ref))
