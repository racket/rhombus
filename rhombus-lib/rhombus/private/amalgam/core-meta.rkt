;; Uses a bare language instead of `racket/base`, since `racket/base`
;; bindings at phase 0 would conflict with Rhombus bindings at phase 1
;; in a cross-phase persistent module
(module core-meta "bare-lang.rkt"
(#%require "../cpp.rkt")
(declare-unsafe-cross-phase-persistent)
(#%require "../bounce.rkt")

;; `#%dynamism` is omitted at phase 1, since an unbound `#%dynamism` means
;; dynamic mode, and a phase-1 `#%dynamism` would conflict with a phase-0
;; `use_static` definition in a cross-phase persistent module
(#%require (for-meta 1 (all-except "core.rkt" #%module-begin #%top-interaction #%dynamism)))
(#%provide (for-meta 1 (all-from "core.rkt")))

(bounce "meta.rkt"
        "expr-macro.rkt"
        "bind-macro.rkt"
        "defn-macro.rkt"
        "decl-macro.rkt"
        "annot-macro.rkt"
        "reducer-macro.rkt"
        "for-clause-macro.rkt"
        "order-macro.rkt"
        "class-clause-macro.rkt"
        "interface-clause-macro.rkt"
        "veneer-clause-macro.rkt"
        "class-clause-primitive-meta-macro.rkt"
        "entry-point-macro.rkt"
        "immediate-callee-macro.rkt"
        "static-info-macro.rkt"
        "repet-macro.rkt"
        "dot-macro.rkt"
        "assign-macro.rkt"
        "import-macro.rkt"
        "export-macro.rkt"
        "module-path-macro.rkt"
        "unquote-binding-macro.rkt"
        "syntax-class-clause-macro.rkt"
        "pattern-clause-macro.rkt"
        "syntax-meta.rkt"
        "space-macro.rkt"
        "space-clause-primitive.rkt"
        "namespace-macro.rkt"
        "syntax-parameter-macro.rkt"
        "key-comp-macro.rkt")

(bounce-meta "space-meta-clause-primitive.rkt"
             "unquote-binding-primitive-meta.rkt"))
