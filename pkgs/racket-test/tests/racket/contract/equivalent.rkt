#lang racket/base
(require "test-util.rkt")

(parameterize ([current-contract-namespace
                (make-basic-contract-namespace 'racket/contract
                                               'racket/list
                                               'racket/class
                                               'racket/math
                                               'racket/sequence)])

  (contract-eval '(define-contract-struct couple (hd tl)))
  (contract-eval '(define-contract-struct triple (a b c)))

  (contract-eval
   '(define (contract-equivalent&check? a b)
      (cond
        [(contract-equivalent? a b)
         (unless (contract-equivalent? b a)
           (eprintf "contract-equivalent? is not symmetric\n  ~s\n  ~s\n"
                    a b))
         (unless (and (contract-stronger? a b)
                      (contract-stronger? b a))
           (eprintf "expected equivalent contracts to be stronger in both directions\n  ~s\n  ~s\n"
                    a b))
         #t]
        [else
         (when (contract-equivalent? b a)
           (eprintf "contract-equivalent? is not symmetric\n  ~s\n  ~s\n"
                    a b))
         #f])))

  (ctest #t contract-equivalent&check? any/c any/c)
  (ctest #f contract-equivalent&check? integer? any/c)

  (ctest #t contract-equivalent&check? (integer-in 0 4) (integer-in 0 4))
  (ctest #f contract-equivalent&check? (integer-in 1 3) (integer-in 0 4))
  (ctest #f contract-equivalent&check? (integer-in 0 4) (integer-in 1 3))
  (ctest #f contract-equivalent&check? (integer-in 0 4) (integer-in 1 #f))
  (ctest #f contract-equivalent&check? (integer-in 0 4) (integer-in #f 3))
  (ctest #f contract-equivalent&check? (integer-in 0 4) (integer-in #f 4))
  (ctest #f contract-equivalent&check? (integer-in 0 #f) (integer-in #f #f))
  (ctest #f contract-equivalent&check? (integer-in #f 0) (integer-in #f #f))
  (ctest #t contract-equivalent&check? (integer-in #f #f) (integer-in #f #f))
  (ctest #t contract-equivalent&check? (integer-in 0 0) (and/c 0 exact?))
  (ctest #t contract-equivalent&check? (and/c 0 exact?) (integer-in 0 0))
  (ctest #t contract-equivalent&check? exact-integer? (integer-in #f #f))
  (ctest #t contract-equivalent&check? (integer-in #f #f) exact-integer?)
  (ctest #t contract-equivalent&check? (integer-in 0 #f) exact-nonnegative-integer?)
  (ctest #t contract-equivalent&check? (integer-in 0 #f) natural?)
  (ctest #t contract-equivalent&check? natural? (integer-in 0 #f))
  (ctest #t contract-equivalent&check? (integer-in 1 #f) exact-positive-integer?)
  (ctest #t contract-equivalent&check? exact-positive-integer? (integer-in 1 #f))
  (ctest #f contract-equivalent&check? natural? exact-integer?) ;; this actually is `integer-in`

  (ctest #t contract-equivalent&check? (integer-in 0 5) (and/c natural? (<=/c 5)))
  (ctest #t contract-equivalent&check? (and/c natural? (<=/c 5)) (integer-in 0 5))
  (ctest #t contract-equivalent&check? (integer-in 0 5) (and/c exact-nonnegative-integer? (<=/c 5)))
  (ctest #t contract-equivalent&check? (and/c exact-nonnegative-integer? (<=/c 5)) (integer-in 0 5))
  (ctest #t contract-equivalent&check? (integer-in 5 #f) (and/c natural? (>=/c 5)))
  (ctest #t contract-equivalent&check? (and/c natural? (>=/c 5)) (integer-in 5 #f))
  (ctest #t contract-equivalent&check? (integer-in 0 #f) (and/c exact-nonnegative-integer? (>=/c -4)))
  (ctest #t contract-equivalent&check? (and/c exact-nonnegative-integer? (>=/c -4)) (integer-in 0 #f))

  (ctest #t contract-equivalent&check? #\a #\a)
  (ctest #t contract-equivalent&check? #\a (char-in #\a #\a))
  (ctest #t contract-equivalent&check? (char-in #\a #\a) (char-in #\a #\a))
  (ctest #f contract-equivalent&check? #\a (char-in #\a #\c))
  (ctest #f contract-equivalent&check? #\a (char-in #\b #\c))
  (ctest #f contract-equivalent&check? (char-in #\f #\q) (char-in #\a #\z))
  (ctest #f contract-equivalent&check? (char-in #\a #\z) (char-in #\f #\q))
  (ctest #f contract-equivalent&check? (between/c 1 3) (between/c 0 4))
  (ctest #f contract-equivalent&check? (between/c 0 4) (between/c 1 3))
  (ctest #t contract-equivalent&check? (between/c 0 4) (between/c 0 4))
  (ctest #t contract-equivalent&check? (between/c -inf.0 +inf.0) real?)
  (ctest #t contract-equivalent&check? real? (between/c -inf.0 +inf.0))
  (ctest #f contract-equivalent&check? (>=/c 3) (>=/c 2))
  (ctest #f contract-equivalent&check? (>=/c 2) (>=/c 3))
  (ctest #t contract-equivalent&check? (>=/c 2) (>=/c 2))
  (ctest #f contract-equivalent&check? (<=/c 3) (<=/c 2))
  (ctest #f contract-equivalent&check? (<=/c 2) (<=/c 3))
  (ctest #t contract-equivalent&check? (<=/c 2) (<=/c 2))
  (ctest #f contract-equivalent&check? (>/c 3) (>/c 2))
  (ctest #f contract-equivalent&check? (>/c 2) (>/c 3))
  (ctest #t contract-equivalent&check? (>/c 2) (>/c 2))
  (ctest #f contract-equivalent&check? (</c 3) (</c 2))
  (ctest #f contract-equivalent&check? (</c 2) (</c 3))
  (ctest #t contract-equivalent&check? (</c 2) (</c 2))
  (ctest #f contract-equivalent&check? (</c 2) (>/c 2))
  (ctest #f contract-equivalent&check? (</c 2) (<=/c 2))
  (ctest #f contract-equivalent&check? (</c 2) (>=/c 2))
  (ctest #f contract-equivalent&check? (>/c 2) (<=/c 2))
  (ctest #f contract-equivalent&check? (>/c 2) (>=/c 2))
  (ctest #f contract-equivalent&check? (</c 2) (<=/c 200))
  (ctest #f contract-equivalent&check? (<=/c 2) (</c 2))
  (ctest #f contract-equivalent&check? (<=/c 1) (</c 2))
  (ctest #f contract-equivalent&check? (>=/c 2) (</c 2))
  (ctest #f contract-equivalent&check? (<=/c 2) (>/c 2))
  (ctest #f contract-equivalent&check? (>=/c 2) (>/c 2))
  (ctest #f contract-equivalent&check? (>=/c 3) (>/c 2))

  (ctest #t contract-equivalent&check? (>/c 0) (and/c real? positive?))
  (ctest #t contract-equivalent&check? (and/c real? positive?) (>/c 0))
  (ctest #t contract-equivalent&check? (</c 0) (and/c real? negative?))
  (ctest #t contract-equivalent&check? (and/c real? negative?) (</c 0))
  (ctest #f contract-equivalent&check? (<=/c 0) (and/c real? (not/c positive?)))
  (ctest #f contract-equivalent&check? (and/c real? (not/c positive?)) (<=/c 0))
  (ctest #f contract-equivalent&check? (>=/c 0) (and/c real? (not/c negative?)))
  (ctest #f contract-equivalent&check? (and/c real? (not/c negative?)) (>=/c 0))

  (ctest #t contract-equivalent&check? (recursive-contract (<=/c 2)) (recursive-contract (<=/c 2)))
  (ctest #f contract-equivalent&check? (recursive-contract (<=/c 2)) (recursive-contract (<=/c 3)))
  (ctest #f contract-equivalent&check? (recursive-contract (<=/c 3)) (recursive-contract (<=/c 2)))
  (let ([f (contract-eval '(λ (x) (recursive-contract (<=/c x))))])
    (ctest #t contract-equivalent&check? (,f 1) (,f 1)))
  (ctest #f contract-equivalent&check?
         (letrec ([c (recursive-contract (-> (<=/c 5) c))]) c)
         (letrec ([c (recursive-contract (-> (<=/c 3) c))]) c))
  (ctest #t contract-equivalent&check?
         (letrec ([c (recursive-contract (-> (<=/c 3) c))]) c)
         (letrec ([c (recursive-contract (-> (<=/c 3) c))]) c))
  (ctest #f contract-equivalent&check?
         (letrec ([c (recursive-contract (-> (<=/c 3) c))]) c)
         (letrec ([c (recursive-contract (-> (<=/c 1) c))]) c))
  (ctest #t contract-equivalent&check?
         (letrec ([c (recursive-contract (-> (<=/c 1) c))]) c)
         (letrec ([c (recursive-contract (-> (<=/c 1) (-> (<=/c 1) c)))]) c))
  (ctest #t contract-equivalent&check?
         (letrec ([c (recursive-contract (-> (<=/c 1) (-> (<=/c 1) c)))]) c)
         (letrec ([c (recursive-contract (-> (<=/c 1) (-> (<=/c 1) (-> (<=/c 1) c))))]) c))
  (ctest #t contract-equivalent&check? (-> integer? integer?) (-> integer? integer?))
  (ctest #f contract-equivalent&check? (-> boolean? boolean?) (-> integer? integer?))
  (ctest #f contract-equivalent&check? (-> (>=/c 3) (>=/c 3)) (-> (>=/c 4) (>=/c 3)))
  (ctest #f contract-equivalent&check? (-> (>=/c 4) (>=/c 3)) (-> (>=/c 3) (>=/c 3)))
  (ctest #f contract-equivalent&check? (-> (>=/c 3) (>=/c 3)) (-> (>=/c 3) (>=/c 2)))
  (ctest #f contract-equivalent&check? (-> (>=/c 3) (>=/c 2)) (-> (>=/c 3) (>=/c 3)))
  (ctest #f contract-equivalent&check? (-> (>=/c 2)) (-> (>=/c 3) (>=/c 3)))
  (ctest #f contract-equivalent&check?
         (-> integer? #:x integer? integer?)
         (-> integer? #:y integer? integer?))
  (ctest #f contract-equivalent&check?
         (-> integer? #:y integer? integer?)
         (-> integer? #:x integer? integer?))
  (ctest #t contract-equivalent&check?
         (-> integer? #:x integer? integer?)
         (-> integer? #:x integer? integer?))
  (ctest #t contract-equivalent&check? (-> #:x (>=/c 3) (>=/c 3)) (-> #:x (>=/c 3) (>=/c 3)))
  (ctest #f contract-equivalent&check? (-> #:x (>=/c 3) (>=/c 3)) (-> #:x (>=/c 3) (>=/c 2)))
  (ctest #t contract-equivalent&check? (-> any/c any/c any) (-> any/c any/c any))
  (ctest #f contract-equivalent&check? (-> any/c any/c any/c any) (-> any/c any/c any))
  (ctest #f contract-equivalent&check? (-> (-> any/c) integer?) (-> (-> any/c) any/c))
  (ctest #t contract-equivalent&check? (-> (-> any/c) integer?) (-> (-> any/c) integer?))
  (ctest #f contract-equivalent&check? (-> (-> any/c) any/c) (-> (-> any/c) integer?))

  (let ([c (contract-eval '(->* () () any))])
    (ctest #t contract-equivalent&check? ,c ,c))
  (let ([c (contract-eval '(->d () () any))])
    (ctest #t contract-equivalent&check? ,c ,c))
  (let ([c (contract-eval '(->i () () any))])
    (ctest #t contract-equivalent&check? ,c ,c))

  (ctest #f contract-equivalent&check?
         (->* () #:pre (zero? (random 10)) any)
         (->* () #:pre (zero? (random 10)) any))
  (ctest #f contract-equivalent&check?
         (->* () integer? #:post (zero? (random 10)))
         (->* () integer? #:post (zero? (random 10))))

  (ctest #t contract-equivalent&check? (or/c null? #f) (or/c null? #f))
  (ctest #f contract-equivalent&check? (or/c null? #f) (or/c boolean? #f))
  (ctest #t contract-equivalent&check? (or/c null? boolean?) (or/c null? boolean?))
  (ctest #t contract-equivalent&check? (or/c null? boolean?) (or/c boolean? null?))
  (ctest #t contract-equivalent&check?
         (or/c null? (-> integer? integer?))
         (or/c null? (-> integer? integer?)))
  (ctest #f contract-equivalent&check?
         (or/c null? (-> boolean? boolean?))
         (or/c null? (-> integer? integer?)))
  (ctest #f contract-equivalent&check? (or/c number? #f) number?)
  (ctest #f contract-equivalent&check? number? (or/c number? #f))
  (ctest #f contract-equivalent&check? (or/c (-> number? number?) #f) (-> number? number?))
  (ctest #f contract-equivalent&check? (-> number? number?) (or/c (-> number? number?) #f))
  (ctest #f contract-equivalent&check? (or/c (-> number? number?) (-> number? number? number?) #f) #f)
  (ctest #f contract-equivalent&check? #f (or/c (-> number? number?) (-> number? number? number?) #f))
  (ctest #f contract-equivalent&check? (or/c real?) (or/c integer? real?))
  (ctest #f contract-equivalent&check? (-> number?) (-> (or/c #f number?)))
  (ctest #f contract-equivalent&check? (-> (or/c #f number?) any/c) (-> number? any/c))
  (ctest #f contract-equivalent&check? (-> (or/c #f number?)) (-> number?))
  (ctest #f contract-equivalent&check? (-> number? any/c) (-> (or/c #f number?) any/c))
  (ctest #t contract-equivalent&check? (first-or/c null? #f) (first-or/c null? #f))
  (ctest #f contract-equivalent&check? (first-or/c null? #f) (first-or/c boolean? #f))
  (ctest #t contract-equivalent&check? (first-or/c null? boolean?) (first-or/c null? boolean?))
  (ctest #t contract-equivalent&check? (first-or/c null? boolean?) (first-or/c boolean? null?))
  (ctest #t contract-equivalent&check?
         (first-or/c null? (-> integer? integer?))
         (first-or/c null? (-> integer? integer?)))
  (ctest #f contract-equivalent&check?
         (first-or/c null? (-> boolean? boolean?))
         (first-or/c null? (-> integer? integer?)))
  (ctest #f contract-equivalent&check? (first-or/c number? #f) number?)
  (ctest #f contract-equivalent&check? number? (first-or/c number? #f))
  (ctest #f contract-equivalent&check? (first-or/c (-> number? number?) #f) (-> number? number?))
  (ctest #f contract-equivalent&check? (-> number? number?) (first-or/c (-> number? number?) #f))
  (ctest #f contract-equivalent&check? (first-or/c (-> number? number?) (-> number? number? number?) #f) #f)
  (ctest #f contract-equivalent&check? #f (first-or/c (-> number? number?) (-> number? number? number?) #f))
  (ctest #f contract-equivalent&check? (first-or/c real?) (first-or/c integer? real?))
  (ctest #f contract-equivalent&check? (-> number?) (-> (first-or/c #f number?)))
  (ctest #f contract-equivalent&check? (-> (first-or/c #f number?) any/c) (-> number? any/c))
  (ctest #f contract-equivalent&check? (-> (first-or/c #f number?)) (-> number?))
  (ctest #f contract-equivalent&check? (-> number? any/c) (-> (first-or/c #f number?) any/c))

  (ctest #t contract-equivalent&check? (first-or/c null? #f) (or/c null? #f))
  (ctest #f contract-equivalent&check? (first-or/c null? #f) (or/c boolean? #f))
  (ctest #t contract-equivalent&check? (first-or/c null? boolean?) (or/c null? boolean?))
  (ctest #t contract-equivalent&check? (first-or/c null? boolean?) (or/c boolean? null?))

  (ctest #t contract-equivalent&check? (or/c null? #f) (first-or/c null? #f))
  (ctest #f contract-equivalent&check? (or/c null? #f) (first-or/c boolean? #f))
  (ctest #t contract-equivalent&check? (or/c null? boolean?) (first-or/c null? boolean?))
  (ctest #t contract-equivalent&check? (or/c null? boolean?) (first-or/c boolean? null?))

  (ctest #t contract-equivalent&check? number? number?)
  (ctest #f contract-equivalent&check? boolean? number?)

  (ctest #t contract-equivalent&check? (parameter/c (between/c 0 5)) (parameter/c (between/c 0 5)))
  (ctest #f contract-equivalent&check? (parameter/c (between/c 0 5)) (parameter/c (between/c 1 4)))
  (ctest #f contract-equivalent&check? (parameter/c (between/c 1 4)) (parameter/c (between/c 0 5)))

  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 1 4) (between/c 0 5))
         (parameter/c (between/c 0 5)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 0 5) (between/c 1 4))
         (parameter/c (between/c 1 4)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 0 5))
         (parameter/c (between/c 1 4) (between/c 0 5)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 1 4))
         (parameter/c (between/c 0 5) (between/c 0 5)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 0 5) (between/c 1 4))
         (parameter/c (between/c 1 4) (between/c 0 5)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 1 4) (between/c 0 5))
         (parameter/c (between/c 0 5) (between/c 1 4)))
  (ctest #f contract-equivalent&check?
         (parameter/c (between/c 0 5))
         (parameter/c (between/c 0 5) (between/c 1 6)))

  (ctest #f contract-equivalent&check? (symbols 'x 'y) (symbols 'x 'y 'z))
  (ctest #f contract-equivalent&check? (symbols 'x 'y 'z) (symbols 'x 'y))
  (ctest #f contract-equivalent&check? (symbols 'x 'y) (symbols 'z 'x 'y))
  (ctest #f contract-equivalent&check? (symbols 'z 'x 'y) (symbols 'x 'y))
  (ctest #t contract-equivalent&check? (symbols 'z 'x 'y) (symbols 'z 'x 'y))
  (ctest #t contract-equivalent&check? (symbols 'z 'x 'y) (symbols 'y 'z 'x))
  (ctest #f contract-equivalent&check? (one-of/c (expt 2 100)) (one-of/c (expt 2 100) 12))

  (ctest #f contract-equivalent&check?
         (or/c (-> (>=/c 3) (>=/c 3)) (-> string?))
         (or/c (-> (>=/c 4) (>=/c 3)) (-> string?)))
  (ctest #t contract-equivalent&check?
         (or/c (-> (>=/c 4) (>=/c 3)) (-> string?))
         (or/c (-> (>=/c 4) (>=/c 3)) (-> string?)))
  (ctest #f contract-equivalent&check?
         (or/c (-> string?) (-> integer? integer?))
         (or/c (-> string?) (-> any/c integer?)))
  (ctest #f contract-equivalent&check?
         (or/c (-> string?) (-> #f integer?))
         (or/c (-> string?) (-> integer? integer?)))
  (ctest #t contract-equivalent&check?
         (or/c (-> string?) (-> integer? integer?) integer? boolean?)
         (or/c (-> string?) (-> integer? integer?) integer? boolean?))
  (ctest #f contract-equivalent&check?
         (or/c (-> string?) (-> integer? integer?) integer? char?)
         (or/c (-> string?) (-> integer? integer?) integer? boolean?))
  (ctest #f contract-equivalent&check?
         (or/c (-> string?) (-> integer? integer?) integer?)
         (or/c (-> string?) (-> integer? integer?) integer? boolean?))
  (ctest #f contract-equivalent&check?
         (or/c (-> string?) (-> integer? integer?) integer?)
         (or/c (-> integer? integer?) integer?))

  (ctest #t contract-equivalent&check? (list/c) '())
  (ctest #t contract-equivalent&check? '() (list/c))
  (ctest #t contract-equivalent&check? (cons/c boolean? integer?) (cons/c boolean? integer?))
  (ctest #f contract-equivalent&check? (cons/c boolean? integer?) (cons/c integer? boolean?))
  (ctest #t contract-equivalent&check? (cons/c number? (listof number?)) (non-empty-listof number?))
  (ctest #t contract-equivalent&check? (and/c pair? (listof number?)) (non-empty-listof number?))
  (ctest #t contract-equivalent&check? (non-empty-listof number?) (and/c (listof number?) pair?))
  (ctest #t contract-equivalent&check? (non-empty-listof number?) (cons/c number? (listof number?)))
  (ctest #t contract-equivalent&check? (non-empty-listof (-> number?))
         (cons/c (-> number?) (listof (-> number?))))
  (ctest #t contract-equivalent&check? (cons/c (-> number?) (listof (-> number?)))
         (non-empty-listof (-> number?)))
  (ctest #f contract-equivalent&check? (cons/c number? (list/c number? number?)) (non-empty-listof number?))
  (ctest #f contract-equivalent&check? (cons/c number? (cons/c number? (listof number?))) (listof number?))
  (ctest #f contract-equivalent&check?
         (cons/c (<=/c 1) (cons/c (<=/c 2) (listof (<=/c 3))))
         (listof (<=/c 4)))
  (ctest #f contract-equivalent&check? (listof number?) (cons/c number? (cons/c number? (listof any/c))))
  (ctest #f contract-equivalent&check? (list*of (<=/c 2)) (list*of (<=/c 3)))
  (ctest #f contract-equivalent&check? (list*of (<=/c 3)) (list*of (<=/c 2)))
  (ctest #t contract-equivalent&check? (list*of (<=/c 3)) (list*of (<=/c 3)))
  (ctest #f contract-equivalent&check? (list*of (<=/c 2) char?) (list*of (<=/c 3) char?))
  (ctest #t contract-equivalent&check? (list*of (<=/c 3) char?) (list*of (<=/c 3) char?))
  (ctest #f contract-equivalent&check? (list*of (<=/c 3) char?) (list*of (<=/c 2) char?))
  (ctest #f contract-equivalent&check? (list*of char? (<=/c 2)) (list*of char? (<=/c 3)))
  (ctest #t contract-equivalent&check? (list*of char? (<=/c 2)) (list*of char? (<=/c 2)))
  (ctest #f contract-equivalent&check? (list*of char? (<=/c 3)) (list*of char? (<=/c 2)))
  (ctest #t contract-equivalent&check? (list*of char? null?) (listof char?))
  (ctest #t contract-equivalent&check? (listof char?) (list*of char? null?))
  (ctest #f contract-equivalent&check? (list*of char? any/c) (listof char?))

  (ctest #t contract-equivalent&check? (treelist/c integer?) (treelist/c integer?))
  (ctest #f contract-equivalent&check? (treelist/c integer?) (treelist/c natural?))
  (ctest #f contract-equivalent&check? (treelist/c natural?) (treelist/c integer?))
  (ctest #t contract-equivalent&check? (mutable-treelist/c integer?) (mutable-treelist/c integer?))
  (ctest #f contract-equivalent&check? (mutable-treelist/c integer?) (mutable-treelist/c natural?))
  (ctest #f contract-equivalent&check? (mutable-treelist/c natural?) (mutable-treelist/c integer?))

  (ctest #f contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 4)))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 4)))
  (ctest #t contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 3)))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3) #:immutable #t) (vectorof (<=/c 4) #:immutable #t))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3) #:immutable #t) (vectorof (<=/c 3)))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 3) #:immutable #f))
  (ctest #f contract-equivalent&check? (vectorof (<=/c 3) #:immutable #f) (vectorof (<=/c 3)))
  (ctest #t contract-equivalent&check? (vectorof (<=/c 3) #:immutable #f) (vectorof (<=/c 3) #:immutable #f))
  (ctest #t contract-equivalent&check? (vectorof (<=/c 3)) (vectorof (<=/c 3)))

  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) (<=/c 3) (<=/c 3)) (vectorof (<=/c 3)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) (<=/c 3) (<=/c 3)) (vectorof (<=/c 4)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) (<=/c 3) (<=/c 3)) (vectorof (<=/c 2)))
  (ctest #t contract-equivalent&check? (vector/c (<=/c 3) (<=/c 2)) (vector/c (<=/c 3) (<=/c 2)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) (<=/c 3)) (vector/c (<=/c 3) (<=/c 2)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) (<=/c 2)) (vector/c (<=/c 3) (<=/c 3)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) #:immutable #t) (vector/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) #:immutable #f) (vector/c (<=/c 3)))
  (ctest #t contract-equivalent&check? (vector/c (<=/c 3) #:immutable #f) (vector/c (<=/c 3) #:immutable #f))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3)) (vector/c (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3)) (vector/c (<=/c 3) #:immutable #f))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 2) #:immutable #t) (vector/c (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (vector/c (<=/c 3) #:immutable #t) (vector/c (<=/c 2) #:immutable #t))

  (ctest #t contract-equivalent&check? (box/c (<=/c 3)) (box/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3)) (box/c (<=/c 2)))
  (ctest #f contract-equivalent&check? (box/c (<=/c 2)) (box/c (<=/c 3)))
  (ctest #t contract-equivalent&check? (box/c (<=/c 3) #:immutable #t) (box/c (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (box/c (<=/c 2) #:immutable #t) (box/c (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3) #:immutable #t) (box/c (<=/c 2) #:immutable #t))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3) #:immutable #t) (box/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3) #:immutable #f) (box/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3)) (box/c (<=/c 3) #:immutable #t))
  (ctest #f contract-equivalent&check? (box/c (<=/c 3)) (box/c (<=/c 3) #:immutable #f))

  (ctest #t contract-equivalent&check? (hash/c integer? symbol?) (hash/c integer? symbol?))
  (ctest #f contract-equivalent&check? (hash/c integer? symbol?) (hash/c symbol? integer?))
  (ctest #f contract-equivalent&check? (hash/c (<=/c 2) symbol?) (hash/c (<=/c 3) symbol?))
  (ctest #f contract-equivalent&check?
         (hash/c (<=/c 2) symbol? #:immutable #t)
         (hash/c (<=/c 3) symbol? #:immutable #t))
  (ctest #t contract-equivalent&check?
         (hash/c (<=/c 2) symbol? #:immutable #t)
         (hash/c (<=/c 2) symbol? #:immutable #t))
  (ctest #f contract-equivalent&check?
         (hash/c (<=/c 3) symbol? #:immutable #t)
         (hash/c (<=/c 2) symbol? #:immutable #t))
  (ctest #t contract-equivalent&check?
         (hash/c (<=/c 2) symbol? #:immutable #f)
         (hash/c (<=/c 2) symbol? #:immutable #f))
  (ctest #f contract-equivalent&check?
         (hash/c (<=/c 2) symbol? #:immutable #f)
         (hash/c (<=/c 2) symbol?))
  (ctest #f contract-equivalent&check?
         (hash/c (<=/c 2) symbol?)
         (hash/c (<=/c 2) symbol? #:immutable #f))

  (contract-eval
   `(let ()
      (define x (flat-rec-contract x (or/c (cons/c x '()) '())))
      (,test #:test-case-name 'flat-rec.1 #t contract-equivalent? x (or/c (cons/c x '()) '()))))
  (contract-eval
   `(let ()
      (define x (flat-rec-contract x (first-or/c (cons/c x '()) '())))
      (,test #:test-case-name 'flat-rec.2 #t contract-equivalent? x (first-or/c (cons/c x '()) '()))))

  (contract-eval
   `(let ()
      (define x (flat-murec-contract ([x (or/c (cons/c x '()) '())]) x))
      (,test #:test-case-name 'flat-murec.1 #t contract-equivalent? x (or/c (cons/c x '()) '()))))
  (contract-eval
   `(let ()
      (define x (flat-murec-contract ([x (first-or/c (cons/c x '()) '())]) x))
      (,test #:test-case-name 'flat-murec.2 #t contract-equivalent? x (first-or/c (cons/c x '()) '()))))

  (ctest #f contract-equivalent&check? "x" string?)
  (ctest #f contract-equivalent&check? string? "x")

  (ctest #f contract-equivalent&check? 1 real?)
  (ctest #f contract-equivalent&check? 1 (between/c -10 10))
  (ctest #f contract-equivalent&check? real? 1)
  (ctest #t contract-equivalent&check? real? real?)
  (ctest #t contract-equivalent&check? 1 1)

  (ctest #f contract-equivalent&check? 'x symbol?)
  (ctest #f contract-equivalent&check? symbol? 'x)

  (ctest #t contract-equivalent&check?
         (flat-named-contract 'name1 #f)
         (flat-named-contract 'name2 #f))
  (ctest #t contract-equivalent&check?
         (flat-named-contract 'name1 (flat-named-contract 'name2 #f))
         (flat-named-contract 'name3 (flat-named-contract 'name4 #f)))
  (ctest #t contract-equivalent&check? (flat-named-contract 'name1 1) (flat-named-contract 'name2 1))
  (ctest #t contract-equivalent&check? (flat-named-contract 'name1 "x") (flat-named-contract 'name2 "x"))
  (ctest #t contract-equivalent&check?
         (flat-named-contract 'name2 (regexp "x"))
         (flat-named-contract 'name2 (regexp "x")))

  (ctest #f contract-equivalent&check? (listof (<=/c 3)) (listof (<=/c 5)))
  (ctest #t contract-equivalent&check? (listof (<=/c 5)) (listof (<=/c 5)))
  (ctest #t contract-equivalent&check? (list/c (<=/c 3) (<=/c 3)) (list/c (<=/c 3) (<=/c 3)))
  (ctest #f contract-equivalent&check? (list/c (<=/c 3) (<=/c 3)) (list/c (<=/c 3) (<=/c 3) (<=/c 3)))
  (ctest #f contract-equivalent&check? (list/c (<=/c 3) (<=/c 3) (<=/c 3)) (list/c (<=/c 3) (<=/c 3)))
  (ctest #f contract-equivalent&check? (list/c (<=/c 3) (<=/c 3)) (listof (<=/c 5)))
  (ctest #f contract-equivalent&check? (list/c (<=/c 3) (<=/c 3)) (non-empty-listof (<=/c 5)))
  (ctest #f contract-equivalent&check? (list/c (<=/c 3)) (non-empty-listof (<=/c 5)))
  (ctest #f contract-equivalent&check? (list/c) (non-empty-listof (<=/c 5)))
  (ctest #f contract-equivalent&check? (list/c) (listof (<=/c 5)))
  (ctest #t contract-equivalent&check? (list/c) (list/c))
  (ctest #t contract-equivalent&check? (listof (<=/c 5)) (listof (<=/c 5)))

  (ctest #t contract-equivalent&check? (*list/c integer? boolean? char?) (*list/c integer? boolean? char?))
  (ctest #f contract-equivalent&check? (list/c integer? boolean? char?) (listof (or/c integer? boolean? char?)))
  (ctest #t contract-equivalent&check? (list/c integer? boolean? char?) (list/c integer? boolean? char?))
  (ctest #t contract-equivalent&check? (listof (or/c integer? boolean? char?)) (listof (or/c integer? boolean? char?)))

  (ctest #f contract-equivalent&check? (promise/c (<=/c 2)) (promise/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (promise/c (<=/c 3)) (promise/c (<=/c 2)))
  (ctest #t contract-equivalent&check? (promise/c (<=/c 2)) (promise/c (<=/c 2)))

  (ctest #f contract-equivalent&check? (syntax/c (<=/c 3)) (syntax/c (<=/c 4)))
  (ctest #f contract-equivalent&check? (syntax/c (<=/c 4)) (syntax/c (<=/c 3)))
  (ctest #t contract-equivalent&check? (syntax/c (<=/c 4)) (syntax/c (<=/c 4)))

  (ctest #f contract-equivalent&check? (sequence/c (<=/c 3)) (sequence/c (<=/c 4)))
  (ctest #f contract-equivalent&check? (sequence/c (<=/c 3) (<=/c 3)) (sequence/c (<=/c 3)))
  (ctest #f contract-equivalent&check? (sequence/c (<=/c 3)) (sequence/c (<=/c 3) (<=/c 3)))
  (ctest #f contract-equivalent&check? (sequence/c (<=/c 4)) (sequence/c (<=/c 3)))
  (ctest #t contract-equivalent&check? (sequence/c (<=/c 4)) (sequence/c (<=/c 4)))
  (ctest #t contract-equivalent&check? (sequence/c (<=/c 4) #:min-count 1) (sequence/c (<=/c 4) #:min-count 1))
  (ctest #f contract-equivalent&check? (sequence/c (<=/c 4) #:min-count 2) (sequence/c (<=/c 4) #:min-count 1))
  (ctest #f contract-equivalent&check? (sequence/c (<=/c 4) #:min-count 2) (sequence/c (<=/c 4)))

  (ctest #t contract-equivalent&check? (parametric->/c (x) (-> x x)) (parametric->/c (x) (-> x x)))
  (ctest #f contract-equivalent&check? (parametric->/c (x) (-> x x)) (parametric->/c (x) (-> x (or/c x #f))))
  (ctest #f contract-equivalent&check? (parametric->/c (x) (-> x x)) (parametric->/c (x) (-> x (first-or/c x #f))))
  (ctest #f contract-equivalent&check? (parametric->/c (x y) (-> x y)) (parametric->/c (x y) (-> x x y)))
  (contract-eval `(define α (new-∀/c)))
  (ctest #f contract-equivalent&check? (-> α α) (-> α (or/c #f α)))
  (ctest #t contract-equivalent&check? (-> α α) (-> α α))
  (ctest #f contract-equivalent&check? (-> α (or/c #f α)) (-> α α))
  (ctest #f contract-equivalent&check? (-> α α) (-> α (first-or/c #f α)))
  (ctest #f contract-equivalent&check? (-> α (first-or/c #f α)) (-> α α))

  (ctest #t contract-equivalent&check?
         (class/c (m (-> any/c (<=/c 3))))
         (class/c (m (-> any/c (<=/c 3)))))
  (ctest #f contract-equivalent&check?
         (class/c (m (-> any/c (<=/c 3))))
         (class/c (m (-> any/c (<=/c 4)))))
  (ctest #f contract-equivalent&check?
         (class/c (m (-> any/c (<=/c 4))))
         (class/c (m (-> any/c (<=/c 3)))))
  (ctest #t contract-equivalent&check?
         (class/c (field [f integer?]))
         (class/c (field [f integer?])))
  (ctest #f contract-equivalent&check?
         (class/c (field [f (<=/c 3)]))
         (class/c (field [f (<=/c 4)])))
  (ctest #f contract-equivalent&check?
         (class/c (field [f (<=/c 4)]))
         (class/c (field [f (<=/c 3)])))
  (ctest #t contract-equivalent&check?
         (class/c (init [f (<=/c 3)]))
         (class/c (init [f (<=/c 3)])))
  (ctest #f contract-equivalent&check?
         (class/c (init [f (<=/c 3)]))
         (class/c (init [f (<=/c 4)])))
  (ctest #f contract-equivalent&check?
         (class/c (init [f (<=/c 4)]))
         (class/c (init [f (<=/c 3)])))
  (ctest #t contract-equivalent&check?
         (class/c (inherit [m (-> any/c (<=/c 3))]))
         (class/c (inherit [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (inherit [m (-> any/c (<=/c 3))]))
         (class/c (inherit [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (inherit [m (-> any/c (<=/c 4))]))
         (class/c (inherit [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (super [m (-> any/c (<=/c 3))]))
         (class/c (super [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (super [m (-> any/c (<=/c 3))]))
         (class/c (super [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (super [m (-> any/c (<=/c 4))]))
         (class/c (super [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (inner [m (-> any/c (<=/c 3))]))
         (class/c (inner [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (inner [m (-> any/c (<=/c 3))]))
         (class/c (inner [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (inner [m (-> any/c (<=/c 4))]))
         (class/c (inner [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (override [m (-> any/c (<=/c 3))]))
         (class/c (override [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (override [m (-> any/c (<=/c 3))]))
         (class/c (override [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (override [m (-> any/c (<=/c 4))]))
         (class/c (override [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (augment [m (-> any/c (<=/c 3))]))
         (class/c (augment [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (augment [m (-> any/c (<=/c 3))]))
         (class/c (augment [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (augment [m (-> any/c (<=/c 4))]))
         (class/c (augment [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (augride [m (-> any/c (<=/c 3))]))
         (class/c (augride [m (-> any/c (<=/c 3))])))
  (ctest #f contract-equivalent&check?
         (class/c (augride [m (-> any/c (<=/c 3))]))
         (class/c (augride [m (-> any/c (<=/c 4))])))
  (ctest #f contract-equivalent&check?
         (class/c (augride [m (-> any/c (<=/c 4))]))
         (class/c (augride [m (-> any/c (<=/c 3))])))
  (ctest #t contract-equivalent&check?
         (class/c (absent m))
         (class/c (absent m)))
  (ctest #f contract-equivalent&check?
         (class/c (absent m n))
         (class/c (absent m)))
  (ctest #f contract-equivalent&check?
         (class/c (absent m))
         (class/c (absent m n)))
  (ctest #t contract-equivalent&check?
         (class/c (absent (field f)))
         (class/c (absent (field f))))
  (ctest #f contract-equivalent&check?
         (class/c (absent (field f g)))
         (class/c (absent (field f))))
  (ctest #f contract-equivalent&check?
         (class/c (absent (field f)))
         (class/c (absent (field f g))))
  (ctest #f contract-equivalent&check?
         (class/c (absent (field x)))
         (class/c (absent x)))
  (ctest #f contract-equivalent&check?
         (class/c (absent x))
         (class/c (absent (field x))))

  (ctest #t contract-equivalent&check?
         (instanceof/c (class/c (m (-> any/c (<=/c 3)))))
         (instanceof/c (class/c (m (-> any/c (<=/c 3))))))
  (ctest #f contract-equivalent&check?
         (instanceof/c (class/c (m (-> any/c (<=/c 3)))))
         (instanceof/c (class/c (m (-> any/c (<=/c 4))))))
  (ctest #f contract-equivalent&check?
         (instanceof/c (class/c (m (-> any/c (<=/c 4)))))
         (instanceof/c (class/c (m (-> any/c (<=/c 3))))))

  (ctest #t contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 3))))
         (object/c (m (-> any/c (<=/c 3)))))
  (ctest #f contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 3))))
         (object/c (m (-> any/c (<=/c 4)))))
  (ctest #t contract-equivalent&check?
         (object/c (field (f (<=/c 4))))
         (object/c (field (f (<=/c 4)))))
  (ctest #f contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 3)))
                   (n (-> any/c any/c)))
         (object/c (m (-> any/c (<=/c 4)))))
  (ctest #f contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 4))))
         (object/c (m (-> any/c (<=/c 3)))))
  (ctest #f contract-equivalent&check?
         (object/c (field (f (<=/c 4))))
         (object/c (field (f (<=/c 3)))))
  (ctest #f contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 3))))
         (object/c (n (-> any/c (<=/c 4)))))
  (ctest #f contract-equivalent&check?
         (object/c (field (x any/c)))
         (object/c (field (y any/c))))
  (ctest #f contract-equivalent&check?
         (object/c (m (-> any/c (<=/c 4))))
         (object/c (m (-> any/c (<=/c 3)))
                   (n (-> any/c any/c))))
  (ctest #f contract-equivalent&check?
         (object/c [m1 (-> any/c integer? integer?)] #:opaque #t)
         (object/c [m1 (-> any/c integer? integer?)]))
  (ctest #f contract-equivalent&check?
         (object/c [m1 (-> any/c integer? integer?)])
         (object/c [m1 (-> any/c integer? integer?)] #:opaque #t))
  (ctest #f contract-equivalent&check?
         (object/c [m1 (-> any/c integer? integer?)] #:opaque-fields #t)
         (object/c [m1 (-> any/c integer? integer?)]))
  (ctest #f contract-equivalent&check?
         (object/c [m1 (-> any/c integer? integer?)])
         (object/c [m1 (-> any/c integer? integer?)] #:opaque-fields #t))

  (ctest #t contract-equivalent&check? (is-a?/c object%) (is-a?/c object%))
  (ctest #f contract-equivalent&check? (is-a?/c (class object% (super-new))) (is-a?/c object%))
  (ctest #f contract-equivalent&check? (is-a?/c object%) (is-a?/c (class object% (super-new))))
  (contract-eval `(define one-interface<%> (interface ())))
  (contract-eval `(define another-interface<%> (interface (one-interface<%>))))
  (ctest #t contract-equivalent&check? (is-a?/c one-interface<%>) (is-a?/c one-interface<%>))
  (ctest #f contract-equivalent&check? (is-a?/c another-interface<%>) (is-a?/c one-interface<%>))
  (ctest #f contract-equivalent&check? (is-a?/c one-interface<%>) (is-a?/c another-interface<%>))
  (ctest #f contract-equivalent&check?
         (is-a?/c (class* object% (one-interface<%>) (super-new)))
         (is-a?/c one-interface<%>))
  (ctest #f contract-equivalent&check?
         (is-a?/c one-interface<%>)
         (is-a?/c (class* object% (one-interface<%>) (super-new))))

  (ctest #t contract-equivalent&check? (subclass?/c object%) (subclass?/c object%))
  (ctest #f contract-equivalent&check? (subclass?/c (class object% (super-new))) (subclass?/c object%))
  (ctest #f contract-equivalent&check? (subclass?/c object%) (subclass?/c (class object% (super-new))))
  (ctest #t contract-equivalent&check?
         (implementation?/c one-interface<%>)
         (implementation?/c one-interface<%>))
  (ctest #f contract-equivalent&check?
         (implementation?/c another-interface<%>)
         (implementation?/c one-interface<%>))
  (ctest #f contract-equivalent&check?
         (implementation?/c one-interface<%>)
         (implementation?/c another-interface<%>))

  (ctest #t contract-equivalent&check? (evt/c integer?) (evt/c integer?))
  (ctest #f contract-equivalent&check? (evt/c integer?) (evt/c boolean?))

  (ctest #t contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) boolean? (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 1 5)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 1 5))))
  (ctest #t contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 1 5)))
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 1 5))))
  (ctest #f contract-equivalent&check?
         (case->m (-> (integer-in 0 10) (integer-in 1 5) (integer-in 0 10))
                  (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 1 5))))
  (ctest #t contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (values (integer-in 0 10) (integer-in 1 11)))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 0 10) any)
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 0 10) (values (integer-in 0 10) (integer-in 1 11)))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (values (integer-in 0 10) (integer-in 1 11)))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 1 10))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> (integer-in 0 10) (integer-in 1 5) (integer-in 1 10))
                 (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (values (integer-in 0 10) (integer-in 1 11)))
                 (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #t contract-equivalent&check?
         (case->m (->       (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (->       (integer-in 0 10) (integer-in 1 5)))
         (case->  (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (-> any/c (integer-in 0 10) (integer-in 1 5))))
  (ctest #f contract-equivalent&check?
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> any/c (integer-in 0 10) (integer-in 1 5)))
         (case->m (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case->m (->       (integer-in 0 10) (integer-in 0 10) (integer-in 1 5))
                  (->       (integer-in 0 10) (integer-in 0 10)))
         (case->  (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (-> any/c (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                 (-> any/c (integer-in 0 10) (integer-in 1 5)))
         (case->m (-> (integer-in 0 10) (integer-in 0 10) (integer-in 1 5))
                  (-> (integer-in 0 10) (integer-in 0 10))))
  (ctest #f contract-equivalent&check?
         (case->m (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (-> (integer-in 0 10) (integer-in 0 10)))
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 1 5))
                 (-> any/c (integer-in 0 10) (integer-in 1 5))))
  (ctest #f contract-equivalent&check?
         (case-> (-> any/c (integer-in 0 10) (integer-in 0 10) (integer-in 1 5))
                 (-> any/c (integer-in 0 10) (integer-in 1 5)))
         (case->m (-> (integer-in 0 10) (integer-in 0 10) (integer-in 0 10))
                  (-> (integer-in 0 10) (integer-in 0 10))))

  ;; chances are, this predicate will accept "x", but
  ;; we don't want to consider it stronger, since it
  ;; will not always accept "x".
  (ctest #f contract-equivalent&check? "x" (λ (x) (not (zero? (random 10000)))))

  (contract-eval
   `(let ()
      (define (non-zero? x) (not (zero? x)))
      (define list-of-numbers
        (or/c null?
              (couple/c number?
                        (recursive-contract list-of-numbers))))
      (define (short-list/less-than n)
        (or/c null?
              (couple/c (<=/c n)
                        (or/c null?
                              (couple/c (<=/c n)
                                        any/c)))))
      (define (short-sorted-list/less-than n)
        (or/c null?
              (couple/dc
               [hd (<=/c n)]
               [tl (hd) (or/c null?
                              (couple/c (<=/c hd)
                                        any/c))])))

      (define (sorted-list/less-than n)
        (or/c null?
              (couple/dc
               [hd (<=/c n)]
               [tl (hd) (sorted-list/less-than hd)])))

      ;; for some reason, the `n' makes it harder to optimize.
      ;; without it, this test isn't as good a test
      (define (closure-comparison-test n)
        (couple/dc
         [hd any/c]
         [tl (hd) (if (< (random n) -1) none/c any/c)]))

      (,test #:test-case-name 'dsc.1 #t contract-equivalent&check? (couple/c any/c any/c) (couple/c any/c any/c))
      (,test #:test-case-name 'dsc.2 #f contract-equivalent&check? (couple/c (>=/c 2) (>=/c 3)) (couple/c (>=/c 4) (>=/c 5)))
      (,test #:test-case-name 'dsc.3 #f contract-equivalent&check? (couple/c (>=/c 4) (>=/c 5)) (couple/c (>=/c 2) (>=/c 3)))
      (,test #:test-case-name 'dsc.4 #f contract-equivalent&check? (couple/c (>=/c 1) (>=/c 5)) (couple/c (>=/c 5) (>=/c 1)))
      (let ([ctc (couple/dc [hd any/c] [tl (hd) any/c])])
        (,test #:test-case-name 'dsc.5 #t contract-equivalent&check? ctc ctc))
      (let ([ctc (couple/dc [hd any/c] [tl (hd) (<=/c hd)])])
        (,test #:test-case-name 'dsc.6 #t contract-equivalent&check? ctc ctc))
      (,test #:test-case-name 'dsc.7 #t contract-equivalent&check? list-of-numbers list-of-numbers)
      (,test #:test-case-name 'dsc.8 #t contract-equivalent&check? (short-list/less-than 4) (short-list/less-than 4))
      (,test #:test-case-name 'dsc.9 #f contract-equivalent&check? (short-list/less-than 4) (short-list/less-than 5))
      (,test #:test-case-name 'dsc.10 #f contract-equivalent&check? (short-list/less-than 5) (short-list/less-than 4))
      (,test #:test-case-name 'dsc.11 #t contract-equivalent&check? (short-sorted-list/less-than 4) (short-sorted-list/less-than 4))
      (,test #:test-case-name 'dsc.12 #f contract-equivalent&check? (short-sorted-list/less-than 4) (short-sorted-list/less-than 5))
      (,test #:test-case-name 'dsc.13 #f contract-equivalent&check? (short-sorted-list/less-than 5) (short-sorted-list/less-than 4))
      (,test #:test-case-name 'dsc.14 #t contract-equivalent&check? (sorted-list/less-than 4) (sorted-list/less-than 4))
      (,test #:test-case-name 'dsc.15 #f contract-equivalent&check? (sorted-list/less-than 4) (sorted-list/less-than 5))
      (,test #:test-case-name 'dsc.16 #f contract-equivalent&check? (sorted-list/less-than 5) (sorted-list/less-than 4))
      (,test #:test-case-name 'dsc.17 #t contract-equivalent&check? (closure-comparison-test 4) (closure-comparison-test 4))
      (,test #:test-case-name 'dsc.18 #f contract-equivalent&check? (closure-comparison-test 4) (closure-comparison-test 5))

      (letrec ([mk-c
                (λ (x)
                  (triple/dc [a (<=/c x)]
                             [b any/c]
                             [c (a b) (or/c #f (mk-c a))]))])
        (,test #:test-case-name 'dsc.19 #t contract-equivalent&check? (mk-c 1) (mk-c 1)))
      (letrec ([mk-c
                (λ (x)
                  (triple/dc [a (<=/c x)]
                             [b any/c]
                             [c (a b) (or/c #f (mk-c a))]))])
        (,test #:test-case-name 'dsc.20 #f contract-equivalent&check? (mk-c 1) (mk-c 2)))))

  (contract-eval
   `(let ()
      (define (non-zero? x) (not (zero? x)))
      (define list-of-numbers
        (first-or/c null?
                    (couple/c number?
                              (recursive-contract list-of-numbers))))
      (define (short-list/less-than n)
        (first-or/c null?
                    (couple/c (<=/c n)
                              (first-or/c null?
                                          (couple/c (<=/c n)
                                                    any/c)))))
      (define (short-sorted-list/less-than n)
        (first-or/c null?
                    (couple/dc
                     [hd (<=/c n)]
                     [tl (hd) (first-or/c null?
                                          (couple/c (<=/c hd)
                                                    any/c))])))

      (define (sorted-list/less-than n)
        (first-or/c null?
                    (couple/dc
                     [hd (<=/c n)]
                     [tl (hd) (sorted-list/less-than hd)])))

      (define (closure-comparison-test n)
        (couple/dc
         [hd any/c]
         [tl (hd) (if (< (random 10) (- n)) none/c  any/c)]))

      (,test #:test-case-name 'couple.1
             #t contract-equivalent&check? (couple/c any/c any/c) (couple/c any/c any/c))
      (,test #:test-case-name 'couple.2
             #f contract-equivalent&check? (couple/c (>=/c 2) (>=/c 3)) (couple/c (>=/c 4) (>=/c 5)))
      (,test #:test-case-name 'couple.3
             #f contract-equivalent&check? (couple/c (>=/c 4) (>=/c 5)) (couple/c (>=/c 2) (>=/c 3)))
      (,test #:test-case-name 'couple.4
             #f contract-equivalent&check? (couple/c (>=/c 1) (>=/c 5)) (couple/c (>=/c 5) (>=/c 1)))
      (let ([ctc (couple/dc [hd any/c] [tl (hd) any/c])])
        (,test #:test-case-name 'couple.5 #t contract-equivalent&check? ctc ctc))
      (let ([ctc (couple/dc [hd any/c] [tl (hd) (<=/c hd)])])
        (,test #:test-case-name 'couple.6 #t contract-equivalent&check? ctc ctc))
      (,test #:test-case-name 'couple.7 #t contract-equivalent&check? list-of-numbers list-of-numbers)
      (,test #:test-case-name 'couple.8 #f contract-equivalent&check? (short-list/less-than 4) (short-list/less-than 5))
      (,test #:test-case-name 'couple.9 #f contract-equivalent&check? (short-list/less-than 5) (short-list/less-than 4))
      (,test #:test-case-name 'couple.10 #t contract-equivalent&check? (short-sorted-list/less-than 4) (short-sorted-list/less-than 4))
      (,test #:test-case-name 'couple.11 #f contract-equivalent&check? (short-sorted-list/less-than 4) (short-sorted-list/less-than 5))
      (,test #:test-case-name 'couple.12 #f contract-equivalent&check? (short-sorted-list/less-than 5) (short-sorted-list/less-than 4))
      (,test #:test-case-name 'couple.13 #t contract-equivalent&check? (sorted-list/less-than 4) (sorted-list/less-than 4))
      (,test #:test-case-name 'couple.14 #f contract-equivalent&check? (sorted-list/less-than 4) (sorted-list/less-than 5))
      (,test #:test-case-name 'couple.15 #f contract-equivalent&check? (sorted-list/less-than 5) (sorted-list/less-than 4))
      (,test #:test-case-name 'couple.16 #t contract-equivalent&check? (closure-comparison-test 4) (closure-comparison-test 4))
      (,test #:test-case-name 'couple.17 #f contract-equivalent&check? (closure-comparison-test 4) (closure-comparison-test 5))

      (letrec ([mk-c
                (λ (x)
                  (triple/dc [a (<=/c x)]
                             [b any/c]
                             [c (a b) (or/c #f (mk-c a))]))])
        (,test #:test-case-name 'couple.18 #t contract-equivalent&check? (mk-c 1) (mk-c 1)))

      (letrec ([mk-c
                (λ (x)
                  (triple/dc [a (<=/c x)]
                             [b any/c]
                             [c (a b) (or/c #f (mk-c a))]))])
        (,test #:test-case-name 'couple.19 #f contract-equivalent&check? (mk-c 1) (mk-c 2)))))


  (contract-eval
   `(let ()

      (struct s (a b))
      (struct t (a b))

      (,test #:test-case-name 'struct/dc.1 #f contract-equivalent&check?
             (struct/dc s
                        [a (>=/c 1)]
                        [b (>=/c 2)])
             (struct/dc s
                        [a (>=/c 2)]
                        [b (>=/c 3)]))
      (,test #:test-case-name 'struct/dc.2 #t contract-equivalent&check?
             (struct/dc s
                        [a (>=/c 2)]
                        [b (>=/c 3)])
             (struct/dc s
                        [a (>=/c 2)]
                        [b (>=/c 3)]))
      (,test #:test-case-name 'struct/dc.3 #f contract-equivalent&check?
             (struct/dc s
                        [a (>=/c 2)]
                        [b (>=/c 3)])
             (struct/dc s
                        [a (>=/c 1)]
                        [b (>=/c 2)]))

      (,test #:test-case-name 'struct/dc.4 #f contract-equivalent&check?
             (struct/dc s
                        [a number?]
                        [b number?])
             (struct/dc t
                        [a number?]
                        [b number?]))

      (,test #:test-case-name 'struct/dc.5 #f contract-equivalent&check?
             (struct/dc t
                        [a number?]
                        [b number?])
             (struct/dc s
                        [a number?]
                        [b number?]))

      (,test #:test-case-name 'struct/dc.6 #f
             contract-equivalent&check?
             (struct/dc s
                        [a integer?]
                        [b integer?])
             (struct/dc s
                        [a integer?]
                        [b integer?]
                        #:inv (a b) #f))

      (,test #:test-case-name 'struct/dc.7 #f
             contract-equivalent&check?
             (struct/dc s
                        [a integer?]
                        [b integer?]
                        #:inv (a b) #f)
             (struct/dc s
                        [a integer?]
                        [b integer?]))


      (define (mk c)
        (struct/dc s
                   [a (>=/c c)]
                   [b (a) (>=/c a)]))
      (define one (mk 1))
      (define two (mk 2))
      (,test #:test-case-name 'struct/dc.8 #t contract-equivalent&check? one one)
      (,test #:test-case-name 'struct/dc.9 #f contract-equivalent&check? one two)
      (,test #:test-case-name 'struct/dc.10 #f contract-equivalent&check? two one)))

  (contract-eval
   `(define imp-ctc
      (make-contract
       #:late-neg-projection (λ (blame) (λ (val neg) (add1 val))))))
  (contract-eval
   `(define imp-struct-ctc
      (let ()
        (struct imp-ctc-struct ()
          #:property prop:contract
          (build-contract-property
           #:late-neg-projection
           (λ (ctc)
             (λ (blame)
               (λ (val neg)
                 (add1 val))))))
        (imp-ctc-struct))))

  (ctest #f contract-equivalent&check? imp-ctc imp-ctc)
  (ctest #f contract-equivalent&check? imp-struct-ctc imp-struct-ctc))
