#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))

(provide convert-static-infos)

(define (convert-static-infos static-infos-flatten
                              get-static-infos
                              convert-static-info)
  (for/list ([static-info (in-list (static-infos-flatten (get-static-infos)))])
    (convert-static-info static-info)))
