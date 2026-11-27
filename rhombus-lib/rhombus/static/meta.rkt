#lang racket/base
(require "../private/bounce.rkt"
         (for-syntax
          racket/base
          (only-in (submod "../private/amalgam.rkt" parse) rhombus-definition)
          (only-in (submod "../private/amalgam.rkt" dynamic-static) use_static)))

(begin-for-syntax
  (rhombus-definition (group use_static)))

;; "../meta.rkt" doesn't export `#%dynamism` (at phase 1), since an
;; unbound `#%dynamism` means dynamic mode
(bounce "../meta.rkt")
(provide (for-syntax
          #%dynamism))
