#lang racket/base

(provide special-comment?
         make-special-comment
         (rename-out [safe-special-comment-value special-comment-value]))

(struct special-comment (value)
  #:authentic
  #:constructor-name make-special-comment)

(define safe-special-comment-value
  (let ([special-comment-value
         (lambda (v)
           (unless (special-comment? v)
             (raise-argument-error 'special-comment-value "special-comment?" v))
           (special-comment-value v))])
    special-comment-value))
