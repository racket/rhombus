#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "../bounce.rkt")

;; Things that are exported as part of `rhombus`, but that have things
;; that bridge to compile-time without needing a `rhombus/meta` import,
;; like the `macro` form or the `binding` class clause. These are
;; not exported by `rhombus/meta` for meta.

(bounce "class-clause-primitive-macro.rkt"
        "macro.rkt"
        "alias.rkt")
