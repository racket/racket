(module string "pre-base.rkt"
  (#%declare #:unsafe-cross-phase-persistent)

  (provide real->decimal-string
           regexp-quote
           pregexp-quote
           regexp-replace-quote
           regexp-match*
           regexp-match-positions*
           regexp-match-peek-positions*
           regexp-split
           regexp-match-exact?
           regexp-try-match
           -regexp-replace* ; exported from "base.rkt" as `regexp-replace*`
           regexp-replaces)
  (require (for-syntax "stxcase-scheme.rkt"))

  ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  (define (real->decimal-string n [digits 2])
    (unless (rational? n)
      (raise-argument-error 'real->decimal-string "rational?"
                            n))
    (unless (exact-nonnegative-integer? digits)
      (raise-argument-error 'real->decimal-string "exact-nonnegative-integer?"
                            digits))
    (let* ([e (expt 10 digits)]
           [num (round (abs (* e (inexact->exact n))))])
      (format
       "~a~a.~a"
       (if (or (negative? n) (equal? n -0.0)) "-" "")
       (quotient num e)
       (if (zero? digits)
         ""
         (let ([s (number->string (remainder num e))])
           (if (= (string-length s) digits)
             s
             (string-append (make-string (- digits (string-length s)) #\0)
                            s)))))))

  ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Regexp utilities

  (define regexp-quote-chars:s #rx"[][.*?+|(){}\\$^]")
  (define regexp-quote-chars:b #rx#"[][.*?+|(){}\\$^]")

  (define (do-regexp-quote who pat:b pat:s s case-sens?)
    (let* ([b? (cond [(bytes? s) #t]
                     [(string? s) #f]
                     [else (raise-argument-error who "(or/c string? bytes?)" s)])]
           [s (if b?
                  (regexp-replace* pat:b s #"\\\\&")
                  (regexp-replace* pat:s s "\\\\&"))])
      (cond [case-sens? s]
            [b?   (bytes-append #"(?i:" s #")")]
            [else (string-append "(?i:" s ")")])))

  (define (regexp-quote s [case-sens? #t])
    (do-regexp-quote
     'regexp-quote
     regexp-quote-chars:b
     regexp-quote-chars:s
     s
     case-sens?))

  (define pregexp-quote-chars:s #rx"[^0-9A-Za-z_]")
  (define pregexp-quote-chars:b #rx#"[^0-9A-Za-z_]")

  (define (pregexp-quote s [case-sens? #t])
    (do-regexp-quote
     'pregexp-quote
     pregexp-quote-chars:b
     pregexp-quote-chars:s
     s
     case-sens?))

  (define (regexp-replace-quote s)
    (cond [(bytes?  s) (regexp-replace* #rx#"[&\\]" s #"\\\\&")]
          [(string? s) (regexp-replace* #rx"[&\\]"  s "\\\\&")]
          [else (raise-argument-error 'regexp-replace-quote
                                      "(or/c string? bytes?)" s)]))

  (define no-empty-edge-table (make-hash))
  (define (no-empty-edge-matches rx n)
    (define (tweaker rx n)
      (if (bytes? rx)
          (bytes-append #"(?:" rx #")(?<="
                        (make-bytes n (char->integer #\.)) #")")
          (format "(?:~a)(?<=~a)" rx (make-bytes n (char->integer #\.)))))
    (define-syntax-rule (->str x) (if (bytes? x) (bytes->string/utf-8 x) x))
    (define-syntax-rule (->bts x) (if (bytes? x) x (string->bytes/utf-8 x)))
    (define-syntax-rule (tweak unwrap wrap convert)
      (let ([tweaked (tweaker (unwrap rx) n)])
        ;; the tweaker is allowed to return a regexp
        (if (or (regexp? tweaked) (byte-regexp? tweaked))
            tweaked
            (wrap (convert tweaked)))))
    (define (run-tweak)
      (cond [(pregexp? rx)      (tweak object-name pregexp ->str)]
            [(regexp?  rx)      (tweak object-name regexp  ->str)]
            [(byte-pregexp? rx) (tweak object-name byte-pregexp ->bts)]
            [(byte-regexp?  rx) (tweak object-name byte-regexp  ->bts)]
            ;; allow getting a string, so if someone needs to go
            ;; from a string to a regexp, there's no penalty
            ;; because of the intermediate regexp being recreated
            [(string? rx) (tweak (lambda (x) x) regexp      ->str)]
            [(bytes?  rx) (tweak (lambda (x) x) byte-regexp ->bts)]
            [else (raise-argument-error
                   'regexp-tweaker
                   "(or/c regexp? byte-regexp? string? bytes?)"
                   rx)]))
    (let ([key (cons n rx)])
      (or (hash-ref no-empty-edge-table key #f)
          (let ([rx* (run-tweak)]) (hash-set! no-empty-edge-table key rx*) rx*))))

  (define (regexp-try-match pattern input-port [start-k 0] [end-k #f] [out #f]
                            [prefix #""])
    (unless (input-port? input-port)
      (raise-argument-error 'regexp-try-match "input-port?" input-port))
    (unless (or (not out) (output-port? out))
      (raise-argument-error 'regexp-try-match "(or/c output-port? #f)" out))
    (let ([m (regexp-match-peek-positions pattern input-port start-k end-k #f
                                          prefix)])
      (and m
           ;; What happens if someone swipes our bytes before we can get them?
           (let ()
             (define drop (caar m))
             ;; drop prefix before match:
             (define before-s (read-bytes drop input-port))
             (when out (write-bytes before-s out))
             ;; Get the matching part, and shift matching indices
             (define s (read-bytes (- (cdar m) drop) input-port))
             (cons s
                   (for/list ([p (in-list (cdr m))])
                     (cond
                       [(not p) #f]
                       [else
                        ;; through lookbehind or lookahead, matches
                        ;; can be in the prefix (negative values) or
                        ;; extend past the read bytes (values more
                        ;; than drop+len)
                        (define start (- (car p) drop))
                        (define end (- (cdr p) drop))
                        (define len (bytes-length s))
                        (cond
                          [(and (start . >= . 0)
                                (end . <= . len))
                           ;; normal case: within read region
                           (subbytes s start end)]
                          [else
                           (define pre-len (bytes-length prefix))
                           (define peek-amt (max 0 (- end len)))
                           (bytes-append
                            (subbytes prefix (min pre-len (+ pre-len drop start)) pre-len)
                            (subbytes before-s (max 0 (min drop (+ drop start))) drop)
                            (subbytes s (max 0 start) (max 0 (min end len)))
                            (if (zero? peek-amt)
                                #""
                                (peek-bytes peek-amt 0 input-port)))])])))))))

  ;; Number of `.` matches that fit in `ipre` immediately before the
  ;; starting position, which is the byte count for a byte regexp. For a
  ;; character regexp, it's the number of characters in the longest
  ;; valid UTF-8 suffix of `ipre`, since `.` doesn't match an invalid
  ;; or partial encoding (e.g., when `ipre` starts mid-character).
  (define (lookbehind-length rx ipre)
    (cond
      [(byte-regexp? rx) (bytes-length ipre)]
      [else
       (let loop ([i 0])
         (or (bytes-utf-8-length ipre #f i)
             (loop (add1 i))))]))

  ;; Helper macro for the regexp functions below, with some utilities.
  (define (bstring-length s)
    (if (bytes? s) (bytes-length s) (string-length s)))

  (define-syntax-rule (regexp-loop
                       name loop start end pattern string ipre
                       success-choose failure-k
                       port-success-k port-success-choose port-failure-k
                       need-leftover? peek?)
    (let* ([string (if (path? string)
                     (if (or (string? pattern) (regexp? pattern))
                       (path->string string)
                       (path->bytes string))
                     string)]
           [len (cond [(string? string) (string-length string)]
                      [(bytes?  string) (bytes-length  string)]
                      [else #f])]
           [orig-rx
            (cond [(or (regexp? pattern)
                       (byte-regexp? pattern))
                   pattern]
                  [(string? pattern) (regexp pattern)]
                  [(bytes? pattern) (byte-regexp pattern)]
                  [else (raise-argument-error
                         'name
                         "(or/c regexp? byte-regexp? string? bytes?)"
                         pattern)])]
           [max-lookbehind (regexp-max-lookbehind orig-rx)])
      (if peek?
        (unless (input-port? string)
          (raise-argument-error 'name "input-port?" string))
        (unless (or len (input-port? string))
          (raise-argument-error
           'name "(or/c string? bytes? path? input-port?)" string)))
      (unless (and (number? start) (exact? start) (integer? start)
                   (start . >= . 0))
        (raise-argument-error 'name "exact-nonnegative-integer?" start))
      (unless (or (not end)
                  (and (number? end) (exact? end) (integer? end)
                       (end . >= . 0)))
        (raise-argument-error 'name "(or/c exact-nonnegative-integer? #f)" end))
      (unless (bytes? ipre)
        (raise-argument-error 'name "bytes?" ipre))
      (unless (or (input-port? string) (and len (start . <= . len)))
        (raise-mismatch-error
         'name
         (format "starting offset index out of range [0,~a]: " len)
         start))
      (unless (or (not end)
                  (and (start . <= . end)
                       (or (input-port? string) (and len (end . <= . len)))))
        (raise-mismatch-error
         'name
         (format "ending offset index out of range [~a,~a]: " start len)
         end))
      (reverse
       (let loop ([acc '()] [start start] [end end] [ipre ipre] [0-ok? #t])
         (let ([rx (if 0-ok?
                     orig-rx
                     (no-empty-edge-matches orig-rx
                                            (add1 (lookbehind-length orig-rx ipre))))])
           (if (and port-success-choose (input-port? string))

             ;; Input port match, get string
             (let* ([_ (when (positive? start)
                         ;; Skip start chars:
                         (let ([s (make-bytes 4096)])
                           (let loop ([n 0])
                             (unless (= n start)
                               (let ([m (read-bytes-avail!
                                         s string 0 (min (- start n) 4096))])
                                 (unless (eof-object? m) (loop (+ n m))))))))]
                    [discarded/leftovers (if need-leftover? #f 0)]
                    [spitout (if need-leftover?
                               (open-output-bytes)
                               (make-output-port
                                'counter always-evt
                                (lambda (s start end flush? breakable?)
                                  (let ([c (- end start)])
                                    (set! discarded/leftovers
                                          (+ c discarded/leftovers))
                                    c))
                                void))]
                    [end (and end (- end start))])
               (let-values ([(ms ipre)
                             (regexp-match/end rx string 0 end spitout ipre
                                               max-lookbehind)])
                 (let* ([m (and ms (car ms))]
                        [discarded/leftovers (if need-leftover?
                                               (get-output-bytes spitout)
                                               discarded/leftovers)]
                        [skipped (if need-leftover?
                                   (bstring-length discarded/leftovers)
                                   discarded/leftovers)]
                        [got (and m (bstring-length m))]
                        [end (and end m (- end skipped got))])
                   (if m
                     (let ([0-ok? (not (zero? got))])
                       (loop (port-success-choose discarded/leftovers ms acc)
                             0 end ipre 0-ok?))
                     (port-failure-k acc discarded/leftovers)))))

             ;; String/port match, get positions
             (let-values ([(m ipre)
                           (if peek?
                             (regexp-match-peek-positions/end
                              rx string start end #f ipre
                              max-lookbehind)
                             (regexp-match-positions/end
                              rx string start end #f ipre
                              max-lookbehind))])
               (if (not m)
                 (failure-k acc start end)
                 (let* ([mstart (caar m)]
                        [mend (cdar m)]
                        [0-ok? (not (= mstart mend))])
                   (if (and port-success-k (input-port? string))
                     (port-success-k
                      (lambda (acc new-start new-end)
                        (loop acc new-start new-end ipre 0-ok?))
                      acc start end m)
                     (loop (success-choose start m acc)
                           mend end ipre 0-ok?)))))))))))

  ;; Returns all the positions at which the pattern matched.
  (define (regexp-match-positions* pattern string [start 0] [end #f] [ipre #""]
                                   #:match-select [match-select car])
    (unless (procedure? match-select)
      (raise-argument-error 'regexp-match-positions* "procedure?" match-select))
    ;; Note: no need for a #:gap-select?, since it is easily inferred from the
    ;; resulting matches
    (if (eq? match-select car)
      ;; common case
      (regexp-loop regexp-match-positions* loop start end pattern string ipre
        ;; success-choose:
        (lambda (start ms acc) (cons (car ms) acc))
        ;; failure-k:
        (lambda (acc start end) acc)
        ;; port-success-k: need to shift index of rest as reading; cannot
        ;; do a tail call without adding another state variable to the
        ;; regexp loop, so this remains inefficient
        (lambda (loop acc start end ms)
          (let ([mstart (caar ms)] [mend (cdar ms)])
            (append (map (lambda (p) (cons (+ mend (car p)) (+ mend (cdr p))))
                         (loop '() 0 (and end (- end mend))))
                    (cons (car ms) acc))))
        ;; other port functions: use string case
        #f #f
        ;; flags
        #f #f)
      ;; using some selector
      (regexp-loop regexp-match-positions* loop start end pattern string ipre
        ;; success-choose:
        (lambda (start ms acc) (cons (match-select ms) acc))
        ;; failure-k:
        (lambda (acc start end) acc)
        ;; port-success-k: need to shift index of rest as reading; cannot
        ;; do a tail call without adding another state variable to the
        ;; regexp loop, so this remains inefficient
        (lambda (loop acc start end ms)
          (let* ([mend (cdar ms)]
                 [rest (loop '() 0 (and end (- end mend)))]
                 [s    (match-select ms)])
            ;; assumes that it's a valid selector (and always works the same,
            ;; ie, does not return a single pair sometimes a list of pairs at
            ;; other times)
            (append
             (map (if (or (and (pair? s) (exact-integer? (car s))) (not s))
                    ;; assume that it returns a single match
                    (lambda (p) (cons (+ mend (car p)) (+ mend (cdr p))))
                    ;; assume that it returns a list
                    (lambda (ps)
                      (map (lambda (p)
                             (and p (cons (+ mend (car p)) (+ mend (cdr p)))))
                           ps)))
                  rest)
             (cons s acc))))
        ;; other port functions: use string case
        #f #f
        ;; flags
        #f #f)))

  ;; Returns all the positions at which the pattern matched.
  (define (regexp-match-peek-positions* pattern string [start 0] [end #f]
                                        [ipre #""]
                                        #:match-select [match-select car])
    (unless (procedure? match-select)
      (raise-argument-error 'regexp-match-peek-positions* "procedure?" match-select))
    (if (eq? match-select car)
      ;; common case
      (regexp-loop regexp-match-peek-positions* loop start end pattern string ipre
        ;; success-choose:
        (lambda (start ms acc) (cons (car ms) acc))
        ;; failure-k:
        (lambda (acc start end) acc)
        ;; port functions: use string case
        #f #f #f
        ;; flags
        #f #t)
      ;; using some selector
      (regexp-loop regexp-match-peek-positions* loop start end pattern string ipre
        ;; success-choose:
        (lambda (start ms acc) (cons (match-select ms) acc))
        ;; failure-k:
        (lambda (acc start end) acc)
        ;; port functions: use string case
        #f #f #f
        ;; flags
        #f #t)))

  ;; Small helper for the functions below
  (define (get-buf+sub string pattern start ipre)
    (let ([buf (if (and (string? string)
                        (or (byte-regexp? pattern) (bytes? pattern)))
                 (string->bytes/utf-8 string (char->integer #\?))
                 string)])
      (values
       buf
       (if (or (bytes? buf)
               (and (path? string)
                    (or (bytes? pattern) (byte-regexp? pattern))))
           (lambda (bstr s e-in)
             (define e (or e-in (bytes-length bstr)))
             (cond
               [(s . >= . start) (subbytes bstr s e)]
               [(e . <= . start) (subbytes ipre
                                           (+ (bytes-length ipre) (- s start))
                                          (+ (bytes-length ipre) (- e start)))]
               [else (bytes-append (subbytes ipre (+ (bytes-length ipre) (- s start)))
                                   (subbytes bstr start e))]))
           (lambda (str s e-in)
             (define e (or e-in (string-length str)))
             (define (find-byte ipre negcnt)
               ;; the last bytes of `ipre` must be a valid UTF-8 encoding of
               ;; `(- negcnt)` characters, or we wouldn't have matched
               (let loop ([pos (bytes-length ipre)] [negcnt negcnt])
                 (cond
                   [(zero? negcnt) pos]
                   [else
                    (let ([pos (sub1 pos)])
                      (define b (bytes-ref ipre pos))
                      (cond
                        [(or (not (bitwise-bit-set? b 7))
                             (bitwise-bit-set? b 6))
                         (loop pos (add1 negcnt))]
                        [else
                         (loop pos negcnt)]))])))
             (cond
               [(s . >= . start) (substring str s e)]
               [(e . <= . start) (bytes->string/utf-8
                                  (subbytes ipre
                                            (find-byte ipre (- s start))
                                            (find-byte ipre (- e start))))]
               [else (string-append (bytes->string/utf-8
                                     (subbytes ipre (find-byte ipre (- s start))))
                                    (substring str start e))]))))))

  ;; Splits a string into a list by removing any piece which matches
  ;; the pattern.
  (define (regexp-split pattern string [start 0] [end #f] [ipre #""])
    (define-values [buf sub] (get-buf+sub string pattern start ipre))
    (regexp-loop regexp-split loop start end pattern buf ipre
      ;; success-choose:
      (lambda (start ms acc) (cons (sub buf start (caar ms)) acc))
      ;; failure-k:
      (lambda (acc start end)
        (cons (if end (sub buf start end) (sub buf start #f)) acc))
      ;; port-success-k:
      #f
      ;; port-success-choose:
      (lambda (leftovers ms acc) (cons leftovers acc))
      ;; port-failure-k:
      (lambda (acc leftover) (if leftover (cons leftover acc) acc))
      ;; flags
      #t #f))

  ;; Like splitting, but insert a replacement between matches
  (define -regexp-replace*
    (let ([regexp-replace*
           (lambda (pattern string orig-replacement [start 0] [end #f] [ipre #""])
             (cond
               [(and (eqv? start 0)
                     (or (eqv? end #f)
                         (eqv? end (cond
                                     [(bytes? string) (bytes-length string)]
                                     [(string? string) (string-length string)]
                                     [else #f]))))
                ;; use primitive implementation, which handles the
                ;; no-match case better and tends to be a little faster
                (regexp-replace* pattern string orig-replacement ipre)]
               [else
                ;; general implementation
                (unless (or (regexp? pattern)
                            (byte-regexp? pattern)
                            (string? pattern)
                            (bytes? pattern))
                  (raise-argument-error 'regexp-replace*
                                        "(or/c regexp? byte-regexp? string? bytes?)"
                                        pattern))
                (unless (or (string? string)
                            (bytes? string))
                  (raise-argument-error 'regexp-replace*
                                        "(or/c string? bytes?)"
                                        string))
                (unless (or (string? orig-replacement)
                            (bytes? orig-replacement)
                            (procedure? orig-replacement))
                  (raise-argument-error 'regexp-replace*
                                        "(or/c string? bytes? procedure?)"
                                        orig-replacement))

                (define needs-string?
                  (and (or (string? pattern) (regexp? pattern))
                       (string? string)))
                (when (and needs-string? (bytes? orig-replacement))
                  (raise-arguments-error 'regexp-replace*
                                         "cannot replace a string with a byte string"
                                         "string-matching regexp" pattern
                                         "string" string
                                         "byte string" orig-replacement))

                (define replacement
                  (if (and (not needs-string?)
                           (string? orig-replacement))
                      (string->bytes/utf-8 orig-replacement)
                      orig-replacement))

                (define-values [buf sub] (get-buf+sub string pattern start ipre))

                (define (checked-apply proc args)
                  (define v (apply proc args))
                  (define (do-raise expected)
                    (raise-result-error
                     '|regexp-replace* (calling given filter procedure)|
                     expected
                     v))
                  (if needs-string?
                      (unless (string? v) (do-raise "string?"))
                      (unless (bytes? v) (do-raise "bytes?")))
                  v)

                (define process-ms
                  (cond
                    [(procedure? replacement)
                     (lambda (ms)
                       (checked-apply
                        replacement
                        (for/list ([m ms])
                          (and m (sub buf (car m) (cdr m))))))]
                    [(regexp-match? #rx#"[\\&]" replacement)
                     (define ((make-do-replac str) ms)
                       (apply
                        bytes-append
                        (let ([get-match
                               (lambda (n)
                                 (if (n . < . (length ms))
                                     (let* ([p (list-ref ms n)]
                                            [s (if (pair? p)
                                                   (sub buf (car p) (cdr p))
                                                   p)])
                                       (if (string? s) (string->bytes/utf-8 s) s))
                                     #""))])
                          (let loop ([pos 0])
                            (let ([m (regexp-match-positions #rx#"[\\&]" str pos)])
                              (if m
                                  (cons (subbytes str pos (caar m))
                                        (cond
                                          [(equal? (char->integer #\&)
                                                   (bytes-ref str (caar m)))
                                           (cons (get-match 0) (loop (cdar m)))]
                                          [(= (cdar m) (bytes-length str))
                                           ;; \ with no following character
                                           (list (get-match 0))]
                                          [(let ([next (bytes-ref str (cdar m))])
                                             (or (and (equal? (char->integer #\&) next)
                                                      #"&")
                                                 (and (equal? (char->integer #\\) next)
                                                      #"\\")
                                                 (and (equal? (char->integer #\$) next)
                                                      #"")))
                                           => (lambda (s)
                                                (cons s (loop (add1 (cdar m)))))]
                                          [else
                                           (let ([n (regexp-match #rx#"^[0-9]+" str
                                                                  (cdar m))])
                                             (if n
                                                 (cons (get-match (string->number
                                                                   (bytes->string/utf-8
                                                                    (car n))))
                                                       (loop (+ (cdar m)
                                                                (bytes-length (car n)))))
                                                 (cons (get-match 0)
                                                       (loop (cdar m)))))]))
                                  (list (subbytes str pos))))))))
                     (cond
                       [(string? replacement)
                        (define do-replac
                          (make-do-replac (string->bytes/utf-8 replacement)))
                        (lambda (ms) (bytes->string/utf-8 (do-replac ms)))]
                       [else (make-do-replac replacement)])]
                    [else (lambda (_) replacement)]))

                (define r
                  (regexp-loop regexp-replace* loop start end pattern buf ipre
                               ;; success-choose:
                               (lambda (start ms acc)
                                 (list* (process-ms ms)
                                        (sub buf start (caar ms))
                                        acc))
                               ;; failure-k:
                               (lambda (acc start end)
                                 (cons (if end (sub buf start end) (sub buf start #f)) acc))
                               ;; port functions: use string case
                               #f #f #f
                               ;; flags
                               #t #f))

                (let-values ([(app sub)
                              (if (bytes? buf)
                                  (values bytes-append subbytes)
                                  (values string-append substring))])
                  (apply app
                         (let* ([r (if end
                                       (append r (list (sub buf end)))
                                       r)]
                                [r (if (eqv? start 0)
                                       r
                                       (cons (sub buf 0 start) r))])
                           r)))]))])
      regexp-replace*))

  ;; Returns all the matches for the pattern in the string, optionally
  ;; other submatches and/or gap strings too.
  (define (regexp-match* pattern string [start 0] [end #f] [ipre #""]
                         #:match-select [match-select car]
                         #:gap-select?  [gap-select   #f])
    (cond
      ;; nonsensical case => throw an error
      [(and (not match-select) (not gap-select))
       ;; An alternative would be to throw '(), but that's non-uniform in that
       ;; it wouldn't consume the contents of a port.  Another alternative is
       ;; to do the full code to consume what's needed, but that's spending
       ;; cycles to always get a '() result.
       (raise
        (exn:fail:contract
         "regexp-match*: one of `match-select' or `gap-select' must be non-#f"
         (current-continuation-marks)))]
      ;; no match-select => same as `regexp-split'
      [(not match-select) (regexp-split pattern string start end ipre)]
      [(not (procedure? match-select))
       (raise-argument-error 'regexp-match* "(or/c procedure? #f)" match-select)]
      ;; uncommon case => full code
      [(not (eq? match-select car))
       (define-values [buf sub] (get-buf+sub string pattern start ipre))
       (regexp-loop regexp-explode loop start end pattern buf ipre
         ;; success-choose:
         (lambda (start ms acc)
           (cons (let ([s (match-select ms)])
                   ;; assumes a valid selector
                   (cond [(not (pair? s)) s] ; #f or '()
                         [(integer? (car s)) (sub buf (car s) (cdr s))]
                         [else (map (lambda (m)
                                      (and m (sub buf (car m) (cdr m))))
                                    s)]))
                 (if gap-select (cons (sub buf start (caar ms)) acc) acc)))
         ;; failure-k:
         (lambda (acc start end)
           (if gap-select
             (cons (if end (sub buf start end) (sub buf start #f)) acc)
             acc))
         ;; port-success-k:
         #f
         ;; port-success-choose:
         (lambda (leftovers ms acc)
           ;; assumes a valid selector too: here it's used with a bytes list so
           ;; it's simple
           (cons (match-select ms) (if gap-select (cons leftovers acc) acc)))
         ;; port-failure-k:
         (lambda (acc leftover)
           (if (and gap-select leftover) (cons leftover acc) acc))
         ;; flags
         gap-select #f)]
      ;; default for matches, but also include gaps
      [gap-select
       (define-values [buf sub] (get-buf+sub string pattern start ipre))
       (regexp-loop regexp-explode loop start end pattern buf ipre
         ;; success-choose:
         (lambda (start ms acc)
           (cons (sub buf (caar ms) (cdar ms))
                 (cons (sub buf start (caar ms)) acc)))
         ;; failure-k:
         (lambda (acc start end)
           (cons (if end (sub buf start end) (sub buf start #f)) acc))
         ;; port-success-k:
         #f
         ;; port-success-choose:
         (lambda (leftovers ms acc) (cons (car ms) (cons leftovers acc)))
         ;; port-failure-k:
         (lambda (acc leftover) (if leftover (cons leftover acc) acc))
         ;; flags
         gap-select #f)]
      ;; default case => optimized with specific code (this is the previous
      ;; functionality of `regexp-explode*' too)
      [else
       (define-values [buf sub] (get-buf+sub string pattern start ipre))
       (regexp-loop regexp-match* loop start end pattern buf ipre
         ;; success-choose:
         (lambda (start ms acc) (cons (sub buf (caar ms) (cdar ms)) acc))
         ;; failure-k:
         (lambda (acc start end) acc)
         ;; port-success-k:
         #f
         ;; port-success-choose:
         (lambda (leftovers ms acc) (cons (car ms) acc))
         ;; port-failure-k:
         (lambda (acc leftover) acc)
         ;; flags
         #f #f)]))

  (define (regexp-match-exact? p s)
    (let ([m (regexp-match-positions p s)])
      (and m (zero? (caar m))
           (= (cdar m)
              (cond [(bytes? s) (bytes-length s)]
                    [(or (byte-regexp? p) (bytes? p))
                     (if (path? s)
                       (bytes-length (path->bytes s))
                       (string-utf-8-length s))]
                    [else
                     (if (path? s)
                       (string-length (path->string s))
                       (string-length s))])))))

  (define (regexp-replaces string replacements)
    (let loop ([str string] [rs replacements])
      (if (null? rs)
        str
        (loop (regexp-replace* (caar rs) str (cadar rs)) (cdr rs)))))

  )
