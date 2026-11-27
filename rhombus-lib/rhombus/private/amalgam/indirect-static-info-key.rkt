#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "static-info.rkt")

(provide #%indirect-static-info)

