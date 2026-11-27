#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require "../version-case.rkt")

(provide pipe-port?)

(meta-if-version-at-least
 "8.15.0.9"
 (void)
 (define (pipe-port? v)
   (and (port? v)
        (with-handlers ([exn:fail? (lambda (x) #f)])
          (pipe-content-length v)))))
