#lang racket/base
(require "wrap.rkt"
         "match.rkt"
         "known.rkt"
         "import.rkt"
         "export.rkt"
         "wrap-path.rkt"
         "gensym.rkt"
         "mutated-state.rkt")

(provide init-inline-fuel
         can-inline?
         inline-clone
         inline-type-id
         known-inline->export-known)

(define inline-base 3)
(define inline-factor 3)
(define init-inline-fuel 8)

(define (can-inline? v)
  (match v
    [`(lambda ,args . ,bodys)
     (smaller-than? bodys (+ inline-base (* inline-factor (args-size args))))]
    [`(case-lambda [,argss . ,bodyss] ...)
     (for/and ([args (in-list argss)]
               [bodys (in-list bodyss)])
       (smaller-than? bodys (+ inline-base (* inline-factor (args-size args)))))]
    [`,_ #f]))

(define (args-size args)
  (cond
    [(wrap-pair? args) (+ 1 (args-size (wrap-cdr args)))]
    [else 1]))

(define (smaller-than? v size)
  (positive?
   (let loop ([v v] [size size])
     (cond
       [(zero? size) 0]
       [(wrap-pair? v)
        (cond
          [(eq? (unwrap (wrap-car v)) 'quote)
           ;; don't copy quoted values other than interned or unreadable symbols
           (let ([v (unwrap (wrap-car (wrap-cdr v)))])
             (if (and (symbol? v)
                      (or (symbol-interned? v)
                          (symbol-unreadable? v)))
                 (sub1 size)
                 0))]
          [(eq? (unwrap (wrap-car v)) '#%foreign-inline)
           (if (memq (unwrap (wrap-car (wrap-cdr (wrap-cdr v)))) '(copy copy*))
               (sub1 size)
               0)]
          [else
           (loop (wrap-cdr v) (loop (wrap-car v) size))])]
       [else (sub1 size)]))))

;; ----------------------------------------

;; All binding identifiers in a clone must be fresh to stay consistent
;; with the unique-variable invariant of expanded/schemified form.

;; When `truncate-paths?` is true, paths in source locations of an
;; imported procedure's body are truncated in the same way as when the
;; procedure's known-value information is serialized. That way, the
;; result is the same whether the exporting linklet was compiled in the
;; same process (where its known-value information was not necessarily
;; prepared for serialization) or loaded from serialized form.
(define (inline-clone k im add-import! mutated imports
                      #:truncate-paths? [truncate-paths? #f])
  (define env (if (known-procedure/can-inline/need-imports? k)
                  ;; The `needed->env` setup can fail if a needed
                  ;; import cannot be made available:
                  (needed->env (known-procedure/can-inline/need-imports-needed k)
                               add-import!
                               im)
                  '()))
  (and
   env
   (match (let ([e (known-procedure/can-inline-expr k)])
            (if (and truncate-paths? im)
                (wrap-truncate-paths e)
                e))
     [`(lambda ,args . ,bodys)
      (define-values (new-args new-env) (clone-args args env mutated))
      `(lambda ,new-args . ,(clone-body bodys new-env mutated))]
     [`(case-lambda [,argss . ,bodyss] ...)
      `(case-lambda ,@(for/list ([args (in-list argss)]
                                 [bodys (in-list bodyss)])
                        (define-values (new-args new-env) (clone-args args env mutated))
                        `[,new-args . ,(clone-body bodys new-env mutated)]))]
     [`,id
      ;; We expect `id` to refer to an imported variable, where inlining the
      ;; imported variable will need to pull from there
      (cond
        [(hash-ref imports (unwrap id) #f)
         => (lambda (im)
              (define i-k (import-lookup im))
              (and (known-procedure/can-inline? i-k)
                   (inline-clone i-k im add-import! mutated imports
                                 #:truncate-paths? truncate-paths?)))]
        [else #f])])))

(define (inline-type-id k im add-import! mutated imports)
  (define type-id (cond
                    [(known-struct-constructor? k)
                     (known-struct-constructor-type-id k)]
                    [(known-struct-predicate? k)
                     (known-struct-predicate-type-id k)]
                    [(known-field-accessor? k)
                     (known-field-accessor-type-id k)]
                    [(known-field-mutator? k)
                     (known-field-mutator-type-id k)]
                    [(known-struct-type-maker? k)
                     (known-struct-type-maker-base-rtd k)]
                    [(known-struct-metatype-ref? k)
                     (known-struct-metatype-ref-type-id k)]
                    [else #f]))
  (define env
    ;; A `needed->env` setup can fail if a needed import cannot be
    ;; made available:
    (cond
      [(not type-id) #f]
      [(not im) '()]
      [(known-struct-constructor/need-imports? k)
       (needed->env (known-struct-constructor/need-imports-needed k)
                    add-import!
                    im)]
      [(known-struct-predicate/need-imports? k)
       (needed->env (known-struct-predicate/need-imports-needed k)
                    add-import!
                    im)]
      [(known-field-accessor/need-imports? k)
       (needed->env (known-field-accessor/need-imports-needed k)
                    add-import!
                    im)]
      [(known-field-mutator/need-imports? k)
       (needed->env (known-field-mutator/need-imports-needed k)
                    add-import!
                    im)]
      [(known-struct-type-maker/need-imports? k)
       (needed->env (known-struct-type-maker/need-imports-needed k)
                    add-import!
                    im)]
      [(known-struct-metatype-ref/need-imports? k)
       (needed->env (known-struct-metatype-ref/need-imports-needed k)
                    add-import!
                    im)]
      [else '()]))
  (and env
       (cond
         [(null? env) type-id]
         [else (clone-expr type-id env mutated)])))

;; Build a mapping from ids in the expr to imports into the current
;; linklet, where `add-import!` arranges for the import to exist as
;; needed and if possible. The result is #f if some import cannot be
;; made available.
(define (needed->env needed add-import! im)
  (for/fold ([env '()]) ([need (in-list needed)])
    (and env
         (let ([id (add-import! im (cadr need) (cddr need))])
           (and id
                (cons (cons (car need) id) env))))))

(define (clone-args args base-env mutated)
  ;; We could try to copy info from `mutated` to generated names,
  ;; but the only possible states are `#f` and `'set!ed`. Since
  ;; that mutated state is note recorded for cross-module inlining,
  ;; just reconstruct `'set!ed` while cloning the body.
  (define env
    (let loop ([args args])
      (cond
        [(wrap-null? args) base-env]
        [(wrap-pair? args)
         (define u (unwrap (wrap-car args)))
         (define g (deterministic-gensym u))
         (cons (cons u g)
               (loop (wrap-cdr args)))]
        [else
         (define u (unwrap args))
         (define g (deterministic-gensym u))
         (cons (cons u g) base-env)])))
  (values (let loop ([args args] [env env])
            (cond
              [(wrap-null? args) '()]
              [(wrap-pair? args)
               (define u (unwrap (wrap-car args)))
               (cons (cdr (car env))
                     (loop (wrap-cdr args) (cdr env)))]
              [else
               (cdr (car env))]))
          env))

(define (clone-body l env mutated)
  (for/list ([e (in-wrap-list l)])
    (clone-expr e env mutated)))

(define (clone-let v env mutated)
  (match v
    [`(,let-id ([,idss ,rhss] ...) ,bodys ...)
     (define-values (rev-new-idss new-env)
       (for/fold ([rev-new-idss null] [env env]) ([ids (in-list idss)])
         (define-values (new-ids new-env) (clone-args ids env mutated))
         (values (cons new-ids rev-new-idss) new-env)))
     `(,let-id ,(for/list ([ids (in-list (reverse rev-new-idss))]
                           [rhs (in-list rhss)])
                  `[,ids ,(clone-expr rhs new-env mutated)])
               . ,(clone-body bodys new-env mutated))]))

(define (clone-expr v env mutated)
  (reannotate
   v
   (match v
     [`(lambda ,args . ,bodys)
      (define-values (new-args new-env) (clone-args args env mutated))
      `(lambda ,new-args . ,(clone-body bodys new-env mutated))]
     [`(case-lambda [,argss . ,bodyss] ...)
      `(case-lambda ,@(for/list ([args (in-list argss)]
                                 [bodys (in-list bodyss)])
                        (define-values (new-args new-env) (clone-args args env mutated))
                        `[,new-args . ,(clone-body bodys new-env mutated)]))]
     [`(quote ,_) v]
     [`(let-values . ,_) (clone-let v env mutated)]
     [`(letrec-values . ,_) (clone-let v env mutated)]
     [`(if ,tst ,thn ,els)
      `(if ,(clone-expr tst env mutated)
           ,(clone-expr thn env mutated)
           ,(clone-expr els env mutated))]
     [`(with-continuation-mark ,key ,val ,body)
      `(with-continuation-mark ,(clone-expr key env mutated)
                               ,(clone-expr val env mutated)
                               ,(clone-expr body env mutated))]
     [`(begin ,exps ...)
      `(begin . ,(clone-body exps env mutated))]
     [`(begin0 ,exps ...)
      `(begin0 . ,(clone-body exps env mutated))]
     [`(begin-unsafe ,exps ...)
      `(begin-unsafe . ,(clone-body exps env mutated))]
     [`(set! ,id ,rhs)
      (define g (clone-expr id env mutated))
      (unless (hash-ref mutated g #f)
        (hash-set! mutated g 'set!ed))
      `(set! ,g ,(clone-expr rhs env mutated))]
     [`(#%variable-reference) v]
     [`(#%variable-reference ,id)
      `(#%variable-reference ,(clone-expr id env mutated))]
     [`(#%foreign-inline . ,_) v]
     [`(,rator . ,_)
      (clone-body v env mutated)]
     [`,_
      (let ([u-v (unwrap v)])
        (cond
          [(symbol? u-v)
           (lookup env u-v v)]
          [else v]))])))

(define (lookup env sym default)
  (cond
    [(null? env) default]
    [(eq? (caar env) sym)
     (cdar env)]
    [else (lookup (cdr env) sym default)]))

;; ----------------------------------------

(define (known-inline->export-known k prim-knowns imports exports added-exports mutated serializable?)
  (cond
    [(known-procedure/can-inline? k)
     (define expr (known-procedure/can-inline-expr k))
     (define needed
       (needed-imports expr prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [(not needed) (known-procedure (known-procedure-arity-mask k))]
       [(hash-empty? needed) (cond
                               [serializable? (known-procedure/can-inline
                                               (known-procedure-arity-mask k)
                                               (wrap-truncate-paths expr))]
                               [else k])]
       [else
        (known-procedure/can-inline/need-imports
         (known-procedure-arity-mask k)
         (if serializable? (wrap-truncate-paths expr) expr)
         (needed->list needed))])]
    [(known-struct-constructor? k)
     (define needed
       (needed-imports (known-struct-constructor-type-id k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-struct-constructor/need-imports (known-procedure-arity-mask k)
                                               (known-constructor-type k)
                                               (known-struct-constructor-type-id k)
                                               (needed->list needed))]
       [else
        (known-constructor (known-procedure-arity-mask k)
                           (known-constructor-type k))])]
    [(known-struct-predicate? k)
     (define needed
       (needed-imports (known-struct-predicate-type-id k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-struct-predicate/need-imports (known-procedure-arity-mask k)
                                             (known-predicate-type k)
                                             (known-struct-predicate-type-id k)
                                             (known-struct-predicate-authentic? k)
                                             (known-struct-predicate-sealed? k)
                                             (needed->list needed))]
       [else
        (known-predicate (known-procedure-arity-mask k)
                         (known-predicate-type k))])]
    [(known-field-accessor? k)
     (define needed
       (needed-imports (known-field-accessor-type-id k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-field-accessor/need-imports (known-procedure-arity-mask k)
                                           (known-accessor-type k)
                                           (known-field-accessor-type-id k)
                                           (known-field-accessor-authentic? k)
                                           (known-field-accessor-pos k)
                                           (known-field-accessor-known-immutable? k)
                                           (needed->list needed))]
       [else
        (known-accessor (known-procedure-arity-mask k)
                        (known-accessor-type k))])]
    [(known-field-mutator? k)
     (define needed
       (needed-imports (known-field-mutator-type-id k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-field-mutator/need-imports (known-procedure-arity-mask k)
                                          (known-mutator-type k)
                                          (known-field-mutator-type-id k)
                                          (known-field-mutator-authentic? k)
                                          (known-field-mutator-pos k)
                                          (needed->list needed))]
       [else
        (known-mutator (known-procedure-arity-mask k)
                       (known-mutator-type k))])]
    [(known-struct-type-maker? k)
     (define needed
       (needed-imports (known-struct-type-maker-base-rtd k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-struct-type-maker/need-imports (known-procedure-arity-mask k)
                                              (known-struct-type-maker-base-rtd k)
                                              (known-struct-type-maker-field-count k)
                                              (known-struct-type-maker-auto-authentic? k)
                                              (needed->list needed))]
       [else
        (known-procedure (known-procedure-arity-mask k))])]
    [(known-struct-metatype-ref? k)
     (define needed
       (needed-imports (known-struct-metatype-ref-type-id k) prim-knowns imports exports added-exports mutated '() '#hasheq()))
     (cond
       [needed
        (known-struct-metatype-ref/need-imports (known-procedure-arity-mask k)
                                                (known-struct-metatype-ref-type-id k)
                                                (known-struct-metatype-ref-pos k)
                                                (needed->list needed))]
       [else
        (known-procedure (known-procedure-arity-mask k))])]
    [else k]))

(define (needed-imports v prim-knowns imports exports added-exports mutated env needed)
  (and
   needed
   (match v
     [`(lambda ,args . ,bodys)
      (body-needed-imports bodys prim-knowns imports exports added-exports mutated (add-args env args) needed)]
     [`(case-lambda [,argss . ,bodyss] ...)
      (for/fold ([needed needed]) ([args (in-list argss)]
                                   [bodys (in-list bodyss)])
        (body-needed-imports bodys prim-knowns imports exports added-exports mutated (add-args env args) needed))]
     [`(quote ,_) needed]
     [`(let-values . ,_) (let-needed-imports v prim-knowns imports exports added-exports mutated env needed)]
     [`(letrec-values . ,_) (let-needed-imports v prim-knowns imports exports added-exports mutated env needed)]
     [`(if ,tst ,thn ,els)
      (needed-imports tst prim-knowns imports exports added-exports mutated env
                      (needed-imports thn prim-knowns imports exports added-exports mutated env
                                      (needed-imports els prim-knowns imports exports added-exports mutated env
                                                      needed)))]
     [`(with-continuation-mark ,key ,val ,body)
      (needed-imports key prim-knowns imports exports added-exports mutated env
                      (needed-imports val prim-knowns imports exports added-exports mutated env
                                      (needed-imports body prim-knowns imports exports added-exports mutated env
                                                      needed)))]
     [`(begin ,exps ...)
      (body-needed-imports exps prim-knowns imports exports added-exports mutated env needed)]
     [`(begin0 ,exps ...)
      (body-needed-imports exps prim-knowns imports exports added-exports mutated env needed)]
     [`(begin-unsafe ,exps ...)
      (body-needed-imports exps prim-knowns imports exports added-exports mutated env needed)]
     [`(set! ,id ,rhs)
      (define u (unwrap id))
      (cond
        [(hash-ref exports id #f)
         ;; Cannot inline assignment to an exported variable
         #f]
        [else
         (needed-imports id prim-knowns imports exports added-exports mutated env
                         (needed-imports rhs prim-knowns imports exports added-exports mutated env
                                         needed))])]
     [`(#%variable-reference . ,_)
      ;; Cannot inline a variable reference
      #f]
     [`(#%foreign-inline ,_ ,mode)
      (and (memq (unwrap mode) '(copy copy*)) needed)]
     [`(,rator . ,_)
      (body-needed-imports v prim-knowns imports exports added-exports mutated env needed)]
     [`,_
      (let ([u-v (unwrap v)])
        (cond
          [(symbol? u-v)
           (cond
             [(not (easily-reconstructed-mutated-state? (hash-ref mutated u-v #f)))
              ;; disallow inlining across module boundaries where the `mutated` pass
              ;; has already run and would not have seen the body to inline
              #f]
             [(or (memq u-v env)
                  (hash-ref prim-knowns u-v #f)
                  (hash-ref needed u-v #f))
              needed]
             [(hash-ref exports u-v #f)
              => (lambda (ex)
                   (hash-set needed u-v (cons (export-ext-id ex) #f)))]
             [(hash-ref imports u-v #f)
              => (lambda (im)
                   (hash-set needed u-v (cons (import-ext-id im)
                                              (import-group-index (import-grp im)))))]
             [(hash-ref added-exports u-v #f)
              => (lambda (ex-id)
                   (hash-set needed u-v (cons (cadr ex-id) #f)))]
             [(simple-mutated-state? (hash-ref mutated u-v #f))
              ;; Free variable, assuming defined but not exported => add export
              (define int-id (deterministic-gensym u-v))
              (define ext-id (let loop ([i 0])
                               (define sym (if (eqv? i 0)
                                               u-v
                                               (string-append (symbol->string u-v) (number->string i))))
                               (cond
                                 [(or (hash-ref exports sym #f)
                                      (hash-ref added-exports sym #f))
                                  (loop (add1 i))]
                                 [else sym])))
              (hash-set! added-exports u-v (list int-id ext-id))
              (hash-set! added-exports '#:added (cons (list u-v ext-id) (hash-ref added-exports '#:added null)))
              (hash-set needed u-v (cons ext-id #f))]
             [else
              ;; Mutated variable, which we don't want to deal with as an export,
              ;; since the linklet variable is set only at the end of the linklet
              #f])]
          [else needed]))])))

(define (body-needed-imports l prim-knowns imports exports added-exports mutated env needed)
  (for/fold ([needed needed]) ([e (in-wrap-list l)])
    (needed-imports e prim-knowns imports exports added-exports mutated env needed)))

(define (let-needed-imports v prim-knowns imports exports added-exports mutated env needed)
  (match v
    [`(,let-id ([,idss ,rhss] ...) ,bodys ...)
     (define new-env (for*/fold ([env env]) ([ids (in-list idss)]
                                             [id (in-list ids)])
                       (cons (unwrap id) env)))
     (body-needed-imports bodys prim-knowns imports exports added-exports mutated new-env
                          (for/fold ([needed needed]) ([rhs (in-list rhss)])
                            (needed-imports rhs prim-knowns imports exports added-exports mutated new-env
                                            needed)))]))

(define (add-args env args)
  (cond
    [(wrap-null? args) env]
    [(wrap-pair? args)
     (add-args (cons (unwrap (wrap-car args)) env)
               (wrap-cdr args))]
    [else
     (cons (unwrap args) env)]))

(define (needed->list needed)
  (hash-map needed cons #t))
