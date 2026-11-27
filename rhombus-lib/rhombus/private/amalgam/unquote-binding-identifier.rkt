#lang racket/base
(begin (require "../cpp.rkt") (declare-unsafe-cross-phase-persistent))
(require (for-syntax racket/base
                     "origin.rkt")
         "pack.rkt"
         "pattern-variable.rkt")

(provide (for-syntax identifier-as-unquote-binding))

(define-for-syntax (identifier-as-unquote-binding id ctx-kind
                                                  #:result [result (lambda (kind pat idrs sidrs vars)
                                                                     (transfer-origin
                                                                      id
                                                                      #`(#,kind #,pat #,idrs #,sidrs #,vars)))]
                                                  #:pattern-variable [pattern-variable list])
  (define-values (pack* unpack*)
    (case ctx-kind
      [(term grouplet) (values #'pack-term* #'unpack-term*)]
      [(group) (values #'pack-group-or-empty* #'unpack-group-or-empty*)]
      [(multi block) (values #'pack-tagged-multi* #'unpack-multi-as-term*)]))
  (let* ([temps (generate-temporaries (list id id))]
         [temp1 (car temps)]
         [temp2 (cadr temps)])
    (result ctx-kind
            temp1
            (list #`[#,temp2 (#,pack* (syntax #,temp1) 0)])
            (list (make-pattern-variable-bind id temp2 unpack* 0))
            (list (pattern-variable (syntax-e id) id temp2 0 unpack* 'stx)))))
