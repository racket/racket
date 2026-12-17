(define/who make-vector
  (case-lambda
   [(n) (make-vector n 0)]
   [(n v)
    (unless (and (fixnum? n)
                 (fx< n 1000))
      (guard-large-allocation who 'vector n (foreign-sizeof 'void*)))
    (#2%make-vector n v)]))

;; ----------------------------------------

(define vector-immutable
  (case-lambda
   [() (vector->immutable-vector '#())]
   [args (let ([vec (apply vector args)])
           (#%$vector-set-immutable! vec)
           vec)]))

(define-syntax (inline:vector-immutable stx)
  (syntax-case stx ()
    [(_) #'(vector->immutable-vector '#())]
    [(_ arg ...)
     #'(let ([vec (vector arg ...)])
         (#%$vector-set-immutable! vec)
         vec)]
    [(_ . args)
     #'(vector-immutable . args)]
    [_ #'vector-immutable]))

;; ----------------------------------------

(define (vector? v)
  (or (#%vector? v)
      (and (impersonator? v)
           (#%vector? (impersonator-val v)))))

(define (mutable-vector? v)
  (or (#%mutable-vector? v)
      (and (impersonator? v)
           (#%mutable-vector? (impersonator-val v)))))

(define (immutable-vector? v)
  (or (#%immutable-vector? v)
      (and (impersonator? v)
           (#%immutable-vector? (impersonator-val v)))))

;; ----------------------------------------

(define-racket-record-type vector-chaperone chaperone
  [fields (immutable ref)
          (immutable set)])
(define-racket-record-type vector-impersonator impersonator
  [fields (immutable ref)
          (immutable set)])

(define/who (chaperone-vector vec ref set . props)
  (check who vector? vec)
  (do-impersonate-vector who make-vector-chaperone vec ref set
                         make-props-chaperone props))

(define/who (impersonate-vector vec ref set . props)
  (check who mutable-vector? :contract "(and/c vector? (not/c immutable?))" vec)
  (do-impersonate-vector who make-vector-impersonator vec ref set
                         make-props-impersonator props))

(define (do-impersonate-vector who make-vector-impersonator vec ref set
                               make-props-impersonator props)
  (check who (procedure-arity-includes/c 3) :or-false ref)
  (check who (procedure-arity-includes/c 3) :or-false set)
  (check-vector-wrapper-consistent who ref set)
  (let ([val (if (impersonator? vec)
                 (impersonator-val vec)
                 vec)]
        [props (add-impersonator-properties who
                                            props
                                            (if (impersonator? vec)
                                                (impersonator-props vec)
                                                empty-hasheq))])
    (if (or ref set)
        (make-vector-impersonator val vec props ref set)
        (make-props-impersonator val vec props))))

(define (set-vector-impersonator-hash!)
  (struct-set-equal+hash! rtd:vector-chaperone
                          #f
                          (lambda (c hash-code)
                            (hash-code (vector-copy c))))
  (struct-set-equal+hash! rtd:vector-impersonator
                          #f
                          (lambda (i hash-code)
                            (hash-code (vector-copy i)))))

(define (check-vector-wrapper-consistent who ref set)
  (unless (eq? (not ref) (not set))
    (raise-arguments-error who
                           "accessor and mutator wrapper must be both `#f` or neither `#f`"
                           "accessor wrapper" ref
                           "mutator wrapper" set)))

;; ----------------------------------------

(define-racket-record-type vector*-chaperone vector-chaperone
  [fields])
(define-racket-record-type vector*-impersonator vector-impersonator
  [fields])

(define/who (chaperone-vector* vec ref set . props)
  (check who vector? vec)
  (do-impersonate-vector* who make-vector*-chaperone vec ref set
                          make-props-chaperone props))

(define/who (impersonate-vector* vec ref set . props)
  (check who mutable-vector? :contract "(and/c vector? (not/c immutable?))" vec)
  (do-impersonate-vector* who make-vector*-impersonator vec ref set
                          make-props-impersonator props))

(define (do-impersonate-vector* who make-vector*-impersonator vec ref set
                                make-props-impersonator props)
  (check who (procedure-arity-includes/c 4) :or-false ref)
  (check who (procedure-arity-includes/c 4) :or-false set)
  (check-vector-wrapper-consistent who ref set)
  (let ([val (if (impersonator? vec)
                 (impersonator-val vec)
                 vec)]
        [props (add-impersonator-properties who
                                            props
                                            (if (impersonator? vec)
                                                (impersonator-props vec)
                                                empty-hasheq))])
    (if (or ref set)
        (make-vector*-impersonator val vec props ref set)
        (make-props-impersonator val vec props))))

;; ----------------------------------------

(define-racket-record-type vector-unsafe-chaperone chaperone
  [fields (immutable vec)])
(define-racket-record-type vector-unsafe-impersonator impersonator
  [fields (immutable vec)])

(define/who (unsafe-impersonate-vector vec alt-vec . props)
  (check who mutable-vector? :contract "(and/c vector? (not/c immutable?))" vec)
  (check who (lambda (p) (and (vector? p) (not (impersonator? p))))
         :contract "(and/c vector? (not/c impersonator?))"
         alt-vec)
  (do-unsafe-impersonate-vector who make-vector-unsafe-impersonator vec alt-vec props))

(define/who (unsafe-chaperone-vector vec alt-vec . props)
  (check who vector? vec)
  (check who (lambda (p) (and (vector? p) (not (impersonator? p))))
         :contract "(and/c vector? (not/c impersonator?))"
         alt-vec)
  (do-unsafe-impersonate-vector who make-vector-unsafe-chaperone vec alt-vec props))

(define (do-unsafe-impersonate-vector who make-vector-unsafe-impersonator vec alt-vec props)
  (let ([val (if (impersonator? vec)
                 (impersonator-val vec)
                 vec)]
        [props (add-impersonator-properties who
                                            props
                                            (if (impersonator? vec)
                                                (impersonator-props vec)
                                                empty-hasheq))])
    (make-vector-unsafe-impersonator val vec props alt-vec)))

;; ----------------------------------------

(define (vector-length vec)
  (if (#%vector? vec)
      (#3%vector-length vec)
      (#%$app/no-inline impersonate-vector-length vec)))

(define (unsafe-vector-length vec)
  (vector-length vec))

(define (vector*-length vec)
  (if (#%vector? vec)
      (#3%vector-length vec)
      (#%$app/no-inline bad-vector*-for-length vec)))

(define (bad-vector*-for-length vec)
  (raise-argument-error 'vector*-length "(and/c vector? (not impersonator?))" vec))

(define (impersonate-vector-length vec)
  (if (and (impersonator? vec)
           (#%vector? (impersonator-val vec)))
      (cond
       [(vector-unsafe-chaperone? vec)
        (#%vector-length (vector-unsafe-chaperone-vec vec))]
       [(vector-unsafe-impersonator? vec)
        (#%vector-length (vector-unsafe-impersonator-vec vec))]
       [else
        (#%vector-length (impersonator-val vec))])
      ;; Let primitive report the error:
      (#2%vector-length vec)))

;; ----------------------------------------

(define (vector-ref vec idx)
  (if (#%$vector-ref-check? vec idx)
      (#3%vector-ref vec idx)
      (#%$app/no-inline impersonate-vector-ref vec idx)))

(define (unsafe-vector-ref vec idx)
  (if (#%vector? vec)
      (#3%vector-ref vec idx)
      (#%$app/no-inline impersonate-vector-ref vec idx)))

(define/who (vector*-ref vec idx)
  (if (#%$vector-ref-check? vec idx)
      (#3%vector-ref vec idx)
      (#%$app/no-inline bad-vector*-ref vec idx)))

(define (bad-vector*-ref vec idx)
  (bad-vector*-op 'vector*-ref #f vec idx))

(define (bad-vector*-op who set? vec idx)
  (cond
   [set?
    (unless (#%mutable-vector? vec)
      (raise-argument-error who "(and/c vector? (not immutable?) (not impersonator?))" vec))]
   [else
    (unless (#%vector? vec)
      (raise-argument-error who "(and/c vector? (not impersonator?))" vec))])
  (check who exact-nonnegative-integer? idx)
  (check-range who "vector" vec idx 'none (fx- (#%vector-length vec) 1)))

(define (impersonate-vector-ref orig idx)
  (if (and (impersonator? orig)
           (#%vector? (impersonator-val orig)))
      (let loop ([o orig])
        (cond
         [(#%vector? o) (#2%vector-ref o idx)]
         [(vector-chaperone? o)
          (let* ([o-next (impersonator-next o)]
                 [val (loop o-next)]
                 [new-val (if (vector*-chaperone? o)
                              (|#%app| (vector-chaperone-ref o) orig o-next idx val)
                              (|#%app| (vector-chaperone-ref o) o-next idx val))])
            (unless (chaperone-of? new-val val)
              (raise-arguments-error 'vector-ref
                                     "chaperone produced a result that is not a chaperone of the original result"
                                     "chaperone result" new-val
                                     "original result" val))
            new-val)]
         [(vector-impersonator? o)
          (let* ([o-next (impersonator-next o)]
                 [val (loop o-next)])
            (if (vector*-impersonator? o)
                (|#%app| (vector-impersonator-ref o) orig o-next idx val)
                (|#%app| (vector-impersonator-ref o) o-next idx val)))]
         [(vector-unsafe-impersonator? o)
          (vector-ref (vector-unsafe-impersonator-vec o)  idx)]
         [(vector-unsafe-chaperone? o)
          (vector-ref (vector-unsafe-chaperone-vec o)  idx)]
         [else (loop (impersonator-next o))]))
      ;; Let primitive report the error:
      (#2%vector-ref orig idx)))

;; ----------------------------------------

(define (vector-set! vec idx val)
  (if (#%$vector-set!-check? vec idx)
      (#3%vector-set! vec idx val)
      (#%$app/no-inline impersonate-vector-set! vec idx val)))

(define (unsafe-vector-set! vec idx val)
  (if (#%vector? vec)
      (#3%vector-set! vec idx val)
      (#%$app/no-inline impersonate-vector-set! vec idx val)))

(define/who (vector*-set! vec idx val)
  (if (#%$vector-set!-check? vec idx)
      (#3%vector-set! vec idx val)
      (#%$app/no-inline bad-vector*-set! vec idx val)))

(define (bad-vector*-set! vec idx val)
  (bad-vector*-op 'vector*-set! #t vec idx))

(define (impersonate-vector-set! orig idx val)
  (cond
   [(not (and (impersonator? orig)
              (mutable-vector? (impersonator-val orig))))
    ;; Let primitive report the error:
    (#2%vector-set! orig idx val)]
   [(or (not (exact-nonnegative-integer? idx))
        (>= idx (vector-length (impersonator-val orig))))
    ;; Let primitive report the index error:
    (#2%vector-set! (impersonator-val orig) idx val)]
   [else
    (let loop ([o orig] [val val])
      (cond
       [(#%vector? o) (#2%vector-set! o idx val)]
       [else
        (let ([next (impersonator-next o)])
          (cond
           [(vector-chaperone? o)
            (let ([new-val (if (vector*-chaperone? o)
                               (|#%app| (vector-chaperone-set o) orig next idx val)
                               (|#%app| (vector-chaperone-set o) next idx val))])
              (unless (chaperone-of? new-val val)
                (raise-arguments-error 'vector-set!
                                       "chaperone produced a result that is not a chaperone of the original result"
                                       "chaperone result" new-val
                                       "original result" val))
              (loop next new-val))]
           [(vector-impersonator? o)
            (loop next
                  (if (vector*-impersonator? o)
                      (|#%app| (vector-impersonator-set o) orig next idx val)
                      (|#%app| (vector-impersonator-set o) next idx val)))]
           [(vector-unsafe-impersonator? o)
            (#2%vector-set! (vector-unsafe-impersonator-vec o) idx val)]
           [(vector-unsafe-chaperone? o)
            (#2%vector-set! (vector-unsafe-chaperone-vec o) idx val)]
           [else (loop next val)]))]))]))

;; ----------------------------------------

(define/who (vector->list vec)
  (cond
   [(#%vector? vec)
    (#3%vector->list vec)]
   [(vector? vec)
    (let ([len (vector-length vec)])
      (let loop ([i len] [accum '()])
        (cond
         [(fx= i 0) accum]
         [else
          (let ([i (fx- i 1)])
            (loop i (cons (vector-ref vec i) accum)))])))]
   [else
    (raise-argument-error who "vector?" vec)]))

;; ----------------------------------------

(define/who vector-copy
  (case-lambda
   [(vec)
    (cond
      [(#%vector? vec)
       (#%vector-copy vec)]
      [else
       (vector-copy vec 0 (and (vector? vec) (vector-length vec)))])]
   [(vec start)
    (vector-copy vec start (and (vector? vec) (vector-length vec)))]
   [(vec start end)
    (cond
      [(#%vector? vec)
       (check who exact-nonnegative-integer? start)
       (check who exact-nonnegative-integer? end)
       (check-range who "vector" vec start end (#%vector-length vec))
       (#%vector-copy vec start (fx- end start))]
      [(vector? vec)
       (check who exact-nonnegative-integer? start)
       (check who exact-nonnegative-integer? end)
       (check-range who "vector" vec start end (vector-length vec))
       (let* ([vec2 (make-vector (- end start))])
         (vector-copy! vec2 0 vec start end)
         vec2)]
      [else
       (raise-argument-error who "vector?" vec)])]))

(define unsafe-vector-copy
  (case-lambda
   [(vec) (vector-copy vec)]
   [(vec start) (vector-copy vec start)]
   [(vec start end) (vector-copy vec start end)]))

(define/who (vector-set/copy vec idx val)
  (cond
    [(#%vector? vec) (#2%vector-set/copy vec idx val)]
    [(vector? vec)
     (check who exact-nonnegative-integer? idx)
     (let ([len (vector-length vec)])
       (unless (< idx len)
         (raise-range-error who "vector" "" idx vec 0 (fx- len 1)))
       (let* ([vec2 (vector-copy vec 0 len)])
         (#%vector-set! vec2 idx val)
         vec2))]
    [else
     (raise-argument-error who "vector?" vec)]))

(define (unsafe-vector-set/copy vec idx val)
  (vector-set/copy vec idx val))

(define (vectors-append vecs)
  (let ([len (let loop ([vecs vecs])
               (cond
                 [(null? vecs) 0]
                 [(vector? (car vecs))
                  (+ (vector-length (car vecs))
                     (loop (cdr vecs)))]
                  [else
                   (raise-argument-error 'vector-append "vector?" (car vecs))]))])
    (let ([dest (make-vector len)])
      (let loop ([vecs vecs] [i 0])
        (cond
          [(null? vecs) dest]
          [else
           (let* ([vec (car vecs)]
                  [len (vector-length vec)])
             (let vloop ([j 0] [i i])
               (cond
                 [(= j len) (loop (cdr vecs) i)]
                 [else
                  (#%vector-set! dest i (vector-ref vec j))
                  (vloop (fx+ j 1) (fx+ i 1))])))])))))
  
(define/who vector-append
  (case-lambda
   [(vec)
    (cond
      [(#%vector? vec) (#%vector-copy vec)]
      [(vector? vec) (vector-copy vec)]
      [else (raise-argument-error who "vector?" vec)])]
   [(vec1 vec2)
    (cond
      [(and (#%vector? vec1) (#%vector? vec2)) (#%vector-append vec1 vec2)]
      [else (vectors-append (list vec1 vec2))])]
   [(vec1 vec2 vec3)
    (cond
      [(and (#%vector? vec1) (#%vector? vec2) (#%vector? vec3)) (#%vector-append vec1 vec2 vec3)]
      [else (vectors-append (list vec1 vec2 vec3))])]
   [vecs (vectors-append vecs)]))

(define unsafe-vector-append
  (case-lambda
   [(vec) (vector-append vec)]
   [(vec1 vec2) (vector-append vec1 vec2)]
   [(vec1 vec2 vec3) (vector-append vec1 vec2 vec3)]
   [vecs (vectors-append vecs)]))

(define/who vector-copy!
  (case-lambda
   [(dest d-start src)
    (vector-copy! dest d-start src 0 (and (vector? src) (vector-length src)))]
   [(dest d-start src s-start)
    (vector-copy! dest d-start src s-start (and (vector? src) (vector-length src)))]
   [(dest d-start src s-start s-end)
    (check who mutable-vector? :contract "(and/c vector? (not/c immutable?))" dest)
    (check who exact-nonnegative-integer? d-start)
    (check who vector? src)
    (check who exact-nonnegative-integer? s-start)
    (check who exact-nonnegative-integer? s-end)
    (let ([d-len (vector-length dest)])
      (check-range who "vector" dest d-start #f d-len)
      (check-range who "vector" src s-start s-end (vector-length src))
      (let ([len (fx- s-end s-start)])
        (check-space who "vector" d-start d-len len)
        (cond
         [(and (#%vector? src) (#%vector? dest))
          (vector*-copy! dest d-start src s-start s-end)]
         [(and (eq? (strip-impersonator dest)
                    (strip-impersonator src))
               (< d-start s-start))
          ;; Need to copy from low to high to be memmove-like
          (let loop ([i 0])
            (unless (fx= i len)
              (vector-set! dest (fx+ d-start i) (vector-ref src (fx+ s-start i)))
              (loop (fx+ i 1))))]
         [else
          (let loop ([i len])
            (unless (fx= 0 i)
              (let ([i (fx1- i)])
                (vector-set! dest (fx+ d-start i) (vector-ref src (fx+ s-start i)))
                (loop i))))])))]))

;; Like `vector-copy!`, but doesn't work on impersonators, and doesn't
;; add its own tests on the vector or range (so unsafe if Rumble is
;; compiled as unsafe)
(define/who vector*-copy!
  (case-lambda
   [(dest dest-start src)
    (vector*-copy! dest dest-start src 0 (#%vector-length src))]
   [(src src-start dest dest-start)
    (vector*-copy! dest dest-start src src-start (#%vector-length src))]
   [(dest dest-start src src-start src-end)
    (let ([len (fx- src-end src-start)])
      (cond
       [(and (eq? (strip-impersonator dest)
                  (strip-impersonator src))
             (< dest-start src-start))
        ;; Need to copy from low to high to be memmove-like
        (let loop ([i 0])
          (unless (fx= len i)
            (#%vector-set! dest (fx+ dest-start i) (vector-ref src (fx+ src-start i)))
            (loop (fx+ i 1))))]
       [else
        (let loop ([i len])
          (unless (fx= 0 i)
            (let ([i (fx1- i)])
              (#%vector-set! dest (fx+ dest-start i) (vector-ref src (fx+ src-start i)))
              (loop i))))]))]))

(define/who vector*-append
  (case-lambda
   [(vec) (#2%vector-append vec)]
   [(vec1 vec2) (#2%vector-append vec1 vec2)]
   [(vec1 vec2 vec3) (#2%vector-append vec1 vec2 vec3)]
   [vecs (#%apply #2%vector-append vecs)]))

(define/who vector*-copy
  (case-lambda
   [(vec) (#2%vector-copy vec)]
   [(vec start)
    (check who #%vector? vec)
    (check who exact-nonnegative-integer? start)
    (check-range who "vector" vec start #f (#%vector-length vec))
    (#2%vector-copy vec start (fx- (#%vector-length vec) start))]
   [(vec start end)
    (check who #%vector? vec)
    (check who exact-nonnegative-integer? start)
    (check who exact-nonnegative-integer? end)
    (check-range who "vector" vec start end (#%vector-length vec))
    (#%vector-copy vec start (fx- end start))]))

(define/who (vector*-set/copy vec idx val)
  (#2%vector-set/copy vec idx val))

(define/who vector->values
  (case-lambda
   [(vec)
    (check who vector? vec)
     (let ([len (vector-length vec)])
       (cond
        [(fx= len 0) (values)]
        [(fx= len 1) (vector-ref vec 0)]
        [(fx= len 2) (values (vector-ref vec 0) (vector-ref vec 1))]
        [(fx= len 3) (values (vector-ref vec 0) (vector-ref vec 1) (vector-ref vec 2))]
        [else (chez:apply values (vector->list vec))]))]
   [(vec start)
    (vector->values vec start (and (vector? vec) (vector-length vec)))]
   [(vec start end)
    (check who vector? vec)
    (check who exact-nonnegative-integer? start)
    (check who exact-nonnegative-integer? end)
    (check-range who "vector" vec start end (vector-length vec))
    (chez:apply values
                (let loop ([start start])
                  (cond
                   [(fx= start end) null]
                   [else (cons (vector-ref vec start)
                               (loop (fx1+ start)))])))]))

(define/who (vector-fill! vec v)
  (cond
   [(#%vector? vec)
    (#3%vector-fill! vec v)]
   [(vector? vec)
    (check who mutable-vector? :contract "(and/c vector? (not immutable?))" vec)
    (let ([len (vector-length vec)])
      (let loop ([i 0])
        (unless (= i len)
          (vector-set! vec i v)
          (loop (fx1+ i)))))]
   [else
    (raise-argument-error who "vector?" vec)]))

(define/who (vector->immutable-vector v)
  (cond
   [(#%vector? v)
    (#3%vector->immutable-vector v)]
   [(vector? v)
    (if (mutable-vector? v)
        (#3%vector->immutable-vector
         (vector-copy v))
        v)]
   [else
    (raise-argument-error who "vector?" v)]))

(define/who make-fxvector
  (case-lambda
   [(n) (make-fxvector n 0)]
   [(n v)
    (unless (and (fixnum? n)
                 (fx< n 1000))
      (guard-large-allocation who 'fxvector n (foreign-sizeof 'void*)))
    (#2%make-fxvector n v)]))

(define/who (shared-fxvector . args)
  (for-each (lambda (x) (check who fixnum? x)) args)
  (register-place-shared (apply #2%fxvector args)))

(define/who make-shared-fxvector
  (case-lambda
   [(size) (make-shared-fxvector size 0)]
   [(size init)
    (check who exact-nonnegative-integer? size)
    (check who fixnum? init)
    (register-place-shared (make-fxvector size init))]))

(define/who vector-extend
  (case-lambda
   [(v new-size)
    (vector-extend v new-size 0)]
   [(v new-size fill)
    (check who vector? v)
    (check who exact-nonnegative-integer? new-size)
    (let ([old-size (vector-length v)])
      (unless (<= old-size new-size)
	(raise-arguments-error who
                               "new length is shorter than existing length"
                               "new length" new-size
                               "existing length" old-size))
      (unless (and (fixnum? new-size)
                   (fx< new-size 1000))
	(guard-large-allocation who 'vector new-size (foreign-sizeof 'void*)))
      (vector-append
       v
       (#3%make-vector (fx- new-size old-size) fill)))]))



(define/who vector*-extend
  (case-lambda
   [(v new-size)
    (vector*-extend v new-size 0)]
   [(v new-size fill)
    (check who #%vector? :contract  "(and/c vector? (not impersonator?))" v)
    (check who exact-nonnegative-integer? new-size)
    (let ([old-size (#%vector-length v)])
      (unless (<= old-size new-size)
	(raise-arguments-error who
                               "new length is shorter than existing length"
                               "new length" new-size
                               "existing length" old-size))
      (unless (and (fixnum? new-size)
                   (fx< new-size 1000))
	(guard-large-allocation who 'vector new-size (foreign-sizeof 'void*)))
      (#%vector-append
       v
       (#3%make-vector (fx- new-size old-size) fill)))]))
