#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide statically-str)

(define statically-str " (based on static information)")
