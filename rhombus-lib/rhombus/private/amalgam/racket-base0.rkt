;; Re-exports only the phase-0 bindings of `racket/base`, for use by
;; ".rhm" implementation modules as `lib("racket/base.rkt")` would be;
;; `racket/base` also exports some bindings at phase 1 (such as `_`),
;; and those would conflict with phase-0 Rhombus bindings in a
;; cross-phase persistent module
(module racket-base0 '#%kernel
  (begin (#%require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
  (#%require (just-meta 0 racket/base))
  (#%provide (all-from racket/base)))
