#lang racket/base
(begin (require "private/cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "private/transform.rkt")

(provide check-transformer-result)
