;; A minimal module language for implementation modules that mostly
;; re-export, where a language like `racket/base` would have phase-0
;; (or phase-1) bindings that conflict with Rhombus bindings at another
;; phase in a cross-phase persistent module
(module bare-lang '#%kernel
  (begin (#%require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
  (#%provide #%module-begin
             #%require
             #%provide
             #%declare))
