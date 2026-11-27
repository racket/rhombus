;; Uses '#%kernel instead of `racket/base`, because `racket/base`
;; exports `_` and `...` at phase 1, which would conflict with the
;; phase-0 bindings from "core.rkt" in a cross-phase persistent module
(module amalgam-core '#%kernel
  (begin (#%require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
  (#%require (all-except "core.rkt" #%module-begin)
             (submod "core.rkt" amalgam-module-begin))

  (#%provide (all-from "core.rkt")
             #%module-begin))
