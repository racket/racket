#lang racket/base
(require
  racket/file
  rackunit
  setup/parallel-build)

(check-exn exn:fail:contract? (λ () (parallel-compile ".")))
(check-exn exn:fail:contract? (λ () (parallel-compile-files (list) #:worker-count 2.5)))
(check-exn exn:fail:contract? (λ () (parallel-compile-files (list) #:handler 5)))

(define temporary-directory (make-temporary-file "parallel-build~a" 'directory))
(check-false (parallel-compile-files (list temporary-directory)))
(check-false (parallel-compile-files (list (build-path temporary-directory "new-directory" ".."))))
(delete-directory/files temporary-directory)

;; A worker that dies while others wait for its lock must not hang the build
(for ([places? '(#t #f)])
  (define dir (make-temporary-file "parallel-build~a" 'directory))
  (define dies (build-path dir "dies.rkt"))
  (define uses (build-path dir "uses.rkt"))
  (call-with-output-file dies
    (λ (o) (write '(module dies racket/base
                     (require (for-syntax racket/base))
                     (begin-for-syntax (sleep 1) (exit 3)))
                  o)))
  (call-with-output-file uses
    (λ (o) (write '(module uses racket/base (require "dies.rkt")) o)))
  (define result 'hung)
  (define t (thread (λ ()
                      (set! result (parallel-compile-files (list dies uses)
                                                           #:worker-count 2
                                                           #:use-places? places?)))))
  (unless (sync/timeout 60 t) (kill-thread t))
  (check-false result)
  (delete-directory/files dir))
