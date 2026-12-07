#lang racket/base

(require (for-syntax racket/base compiler/cm-accomplice setup/getinfo))

(provide handoff-version)

(define-syntax (read-version stx)
  (define-values (directory _name _directory?) (split-path (syntax-source stx)))
  (define root (simplify-path (build-path directory 'up)))
  (register-external-file (build-path root "info.rkt"))
  (datum->syntax stx ((get-info/full root) 'version)))

(define handoff-version (read-version))
