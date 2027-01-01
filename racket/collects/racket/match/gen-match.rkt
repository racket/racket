#lang racket/base
(#%declare #:unsafe-cross-phase-persistent)

(require "patterns.rkt" "compiler.rkt"
         (only-in "stxtime.rkt" current-form-name)
         syntax/stx syntax/parse/pre racket/syntax
         (for-template racket/base
                       (only-in "runtime.rkt" match:error)
                       (only-in "stx-runtime.rkt" fail)))

(define (syntax-srclocs stx)
  (list (srcloc (syntax-source stx)
                (syntax-line stx)
                (syntax-column stx)
                (syntax-position stx)
                (syntax-span stx))))

(provide go go/one)

;; this transforms `match'-style clauses into ones acceptable to `go'
;; go : syntax syntax syntax -> syntax
(define (go/one parse stx expr clauses)
  (define-syntax-class cl
    #:description "a clause with a pattern and a result"
    (pattern [p . rhs]
             #:with res (syntax/loc this-syntax [(p) . rhs])))
  (syntax-parse clauses
    #:context stx
    [(c:cl ...)
     (go parse stx (quasisyntax/loc expr (#,expr))
         #'(c.res ...))]))

;; this parses the clauses using parse, then compiles them
;; go : syntax syntax syntax -> syntax
(define (go parse stx es clauses)
  (with-disappeared-uses
    (syntax-parse clauses
      #:context stx
      [([pats . rhs] ...)
       (unless (syntax->list es)
         (raise-syntax-error 'match* "expected a sequence of expressions to match" es))
       (define/with-syntax form-name
         (syntax-case stx ()
           [(fname . _)
            (identifier? #'fname)
            (syntax-e #'fname)]
           [_ 'match]))
       (define len (length (syntax->list es)))
       (define srcloc-stx (datum->syntax #f 'srcloc stx))
       (define/with-syntax (xs ...) (generate-temporaries es))
       (define/with-syntax (exprs ...) es)
       (define/with-syntax outer-fail (generate-temporary #'fail))
       (define/with-syntax orig-expr (if (= 1 len) (stx-car #'(xs ...)) #'(list xs ...)))
       (define/with-syntax raise-error
         (quasisyntax/loc stx (match:error orig-expr (quote #,(syntax-srclocs srcloc-stx)) 'form-name)))
       (define parsed-clauses
         (for/list ([clause (syntax->list clauses)]
                    [pats (syntax->list #'(pats ...))]
                    [rhs (syntax->list #'(rhs ...))])
           (unless (syntax->list pats)
             (raise-syntax-error 'match* "expected a sequence of patterns" pats))
           (define lp (length (syntax->list pats)))
           (unless (= len lp)
             (raise-syntax-error 
              'match (format "wrong number of match clauses, expected ~a and got ~a" len lp) pats))
           (define (mk unm rhs)
             (make-Row (parameterize ([current-form-name (syntax-e #'form-name)])
                         (for/list ([p (syntax->list pats)]) (parse p)))
                       (syntax-property
                        (datum->syntax rhs (syntax-e rhs) stx rhs)
                        'feature-profile:pattern-matching 'antimark)
                       unm null))
           ;; NOTE: parse-options must generate code at a tail-position,
           ;; so that (fail) works correctly.
           (define (parse-options rhs #:after [after #f])
             (syntax-parse rhs
               [()
                (raise-syntax-error
                 'match
                 (string-append
                  "expected at least one expression for the match clause body"
                  (if after
                      (string-append " after " after)
                      ""))
                 clause)]

               [(#:when e rest ...)
                #`(if e
                      #,(parse-options #'(rest ...) #:after "#:when option")
                      (fail))]
               [(#:when . _)
                (raise-syntax-error 'match "expected a cond-expr after #:when" clause)]

               [(#:do [do-body ...] rest ...)
                #`(let ()
                    do-body ...
                    #,(parse-options #'(rest ...) #:after "#:do option"))]
               [(#:do . _)
                (raise-syntax-error 'match "expected a sequence of do-bodys after #:do" clause)]

               [(rest ...) #'(let () rest ...)]))

           (syntax-parse rhs
             [(((~datum =>) unm) rest ...)
              (unless (identifier? #'unm)
                (raise-syntax-error 'match
                                    "expected an identifier after `=>`"
                                    #'unm))
              (mk #'unm (parse-options #'(rest ...) #:after "=> option"))]
             [(rest ...)
              (mk #f (parse-options #'(rest ...)))])))
       (define/with-syntax body
         (compile* (syntax->list #'(xs ...)) parsed-clauses #'outer-fail))
       (define/with-syntax (exprs* ...)
         (for/list ([e (in-list (syntax->list #'(exprs ...)))])
           (syntax-property e 'feature-profile:pattern-matching 'antimark)))
       (syntax-property
        (quasisyntax/loc stx
          (let ([xs exprs*] ...)
            (let ([outer-fail
                   #,(syntax-property
                      #'(λ () raise-error)
                      'typechecker:called-in-tail-position #t)])
              body)))
        'feature-profile:pattern-matching #t)])))
