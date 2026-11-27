#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide version)

;; keep in sync with package version at "../../../info.rkt"
(define version "1.1.0.4")
