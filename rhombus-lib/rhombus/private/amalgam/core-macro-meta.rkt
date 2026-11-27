#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(require (for-syntax "core-macro.rkt"))
(provide (for-syntax (all-from-out "core-macro.rkt")))
