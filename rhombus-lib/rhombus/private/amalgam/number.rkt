#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (submod "arithmetic.rkt" static-infos))

(provide (all-from-out (submod "arithmetic.rkt" static-infos)))
