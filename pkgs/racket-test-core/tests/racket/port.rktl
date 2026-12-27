
(load-relative "loadtest.rktl")
(require compiler/find-exe)

(Section 'port)

(define (call-in-temporary-directory thunk)
  (define dir (make-temporary-file "tmp~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-directory dir])
       (thunk)))
   (lambda () (delete-directory dir))))

(define thread-procs (list thread
                           (lambda (thunk) (thread #:pool 'own thunk))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tests for progress events and commits

(define (test-hello-port p commit-eof?)
  (let ([progress-evt1 (port-progress-evt p)])
    (test #t evt? progress-evt1)
    (test #t progress-evt? progress-evt1)
    (test #t progress-evt? progress-evt1 p)
    (test #f progress-evt? progress-evt1 (open-input-string ""))
    (test #f sync/timeout 0 progress-evt1)
    (test #f sync/timeout 0 progress-evt1)
    (test #\h read-char p)
    (test progress-evt1 sync/timeout 0 progress-evt1)
    (let ([progress-evt2 (port-progress-evt p)])
      (test #f sync/timeout 0 progress-evt2)
      (test #\e peek-char p)
      (test #f sync/timeout 0 progress-evt2)
      (test #f port-commit-peeked 1 progress-evt1 always-evt p)
      (test #t port-commit-peeked 1 progress-evt2 always-evt p)
      (test progress-evt1 sync/timeout 0 progress-evt1)
      (test progress-evt2 sync/timeout 0 progress-evt2)
      (let ([progress-evt3 (port-progress-evt p)])
	(test #\l peek-char p)
	(test #\l peek-char p 1)
	(test #\o peek-char p 2)
	(test eof peek-char p 3)
	(test eof peek-char p 4)
	(test #t port-commit-peeked 2 progress-evt3 always-evt p)
	(test #\o peek-char p)
	(test eof peek-char p 1)
	(let ([progress-evt4 (port-progress-evt p)])
	  (test #f sync/timeout 0 progress-evt4)
	  (test #t port-commit-peeked (if commit-eof? 2 1) progress-evt4 always-evt p)
	  (test progress-evt4 sync/timeout 0 progress-evt4)
	  (let ([progress-evt5 (port-progress-evt p)])
	    (test #f sync/timeout 0 progress-evt5)
	    (test eof peek-char p)
	    (test eof read-char p)
	    (test #f sync/timeout 0 progress-evt5)
            ;; it happens that a commit of EOF succeeds for tested ports:
	    (test #t port-commit-peeked 1 progress-evt5 always-evt p)))))))

(test-hello-port (open-input-string "hello") #f)
(test-hello-port (open-input-string "hello") #t)
(let ([test-pipe
       (lambda (commit-eof?)
	 (let-values ([(r w) (make-pipe)])
	   (write-string "hello" w)
	   (close-output-port w)
	   (test-hello-port r commit-eof?)))])
  (test-pipe #f)
  (test-pipe #t))
(let ([test-file
       (lambda (commit-eof?)
         (call-in-temporary-directory
          (lambda ()
            (with-output-to-file "tmp8"
              #:exists 'truncate/replace
              (lambda () (write-string "hello")))
            (define p (open-input-file "tmp8"))
            (test-hello-port p commit-eof?)
            (close-input-port p)
            (delete-file "tmp8"))))])
  (test-file #f)
  (test-file #t))

(let-values ([(r w) (make-pipe)])
  (test #t pipe-port? r)
  (test #t pipe-port? w)
  (write-byte 200 w)
  (test #t byte-ready? r)
  (test #f char-ready? r))

;; Progress evts for a closed port should start out ready:
(let ()
  (define-values (i o) (make-pipe))
  (close-input-port i)
  (test #t evt? (sync/timeout 0 (port-progress-evt i)))
  (test 0 peek-bytes-avail! (make-bytes 10) 0 (port-progress-evt i) i))

(test #f pipe-port? (open-input-string ""))
(test #f pipe-port? (open-output-string))

;; Pipes wrapped by structures with `prop:input-port` and `prop:output-port`
(let ()
  (struct wrapped-in (p) #:property prop:input-port 0)
  (struct wrapped-out (p) #:property prop:output-port 0)
  (define-values (r w) (make-pipe))
  (test #t pipe-port? (wrapped-in r))
  (test #t pipe-port? (wrapped-out w))
  (write-bytes #"abc" w)
  (test 3 pipe-content-length (wrapped-in r))
  (test 3 pipe-content-length (wrapped-out w)))

;; A custom port's read procedure that reports more bytes than fit is
;; an error, and nothing is written outside the requested range
(for ([evt? '(#f #t)])
  (define dest (make-bytes 200 (char->integer #\.)))
  (define in (make-input-port 'too-many
                              (lambda (bstr)
                                (if evt?
                                    (wrap-evt always-evt (lambda (v) 170))
                                    170))
                              #f
                              void))
  (when (eq? 'chez-scheme (system-type 'vm))
    ;; read directly into `dest` (BC can't set a custom port's buffer mode)
    (file-stream-buffer-mode in 'none))
  (err/rt-test (read-bytes-avail! dest in 2 5)
               exn:fail:contract?
               #rx"result integer is larger than the supplied byte string")
  (test (make-bytes 195 (char->integer #\.)) subbytes dest 5))

;; A custom port's read procedure can redirect to a pipe, and a non-blocking
;; read should get bytes from the pipe right away, including when the
;; read procedure's argument is a fresh byte string (as when the port has
;; a peek procedure)
(for* ([peek? '(#f #t)]
       [wrap? '(#f #t)])
  (struct wrapped-in (p) #:property prop:input-port 0)
  (define-values (r w) (make-pipe))
  (define r* (if wrap? (wrapped-in r) r))
  (define in (make-input-port 'redirect
                              (lambda (bstr)
                                (if (byte-ready? r)
                                    r*
                                    (wrap-evt r (lambda (v) 0))))
                              (and peek?
                                   (lambda (bstr skip evt)
                                     (define n (peek-bytes-avail!* bstr skip evt r))
                                     (if (eqv? n 0)
                                         (wrap-evt r (lambda (v) 0))
                                         n)))
                              void))
  (define bstr (make-bytes 2))
  (test 0 read-bytes-avail!* bstr in)
  (write-bytes #"x" w)
  (test 1 read-bytes-avail!* bstr in)
  (test #"x" subbytes bstr 0 1)
  (test 0 read-bytes-avail!* bstr in)
  (write-bytes #"yz" w)
  (test 2 read-bytes-avail!* bstr in)
  (test #"yz" values bstr)
  (write-bytes #"q" w)
  (test 1 read-bytes-avail! bstr in)
  (test #"q" subbytes bstr 0 1))

;; A custom port's write procedure can redirect to a pipe, possibly wrapped
(for ([wrap? '(#f #t)])
  (struct wrapped-out (p) #:property prop:output-port 0)
  (define-values (r w) (make-pipe))
  (define w* (if wrap? (wrapped-out w) w))
  (define out (make-output-port 'redirect
                                w
                                (lambda (bstr start end non-block? breakable?)
                                  (if (or non-block? (= start end))
                                      (write-bytes-avail* bstr w start end)
                                      w*))
                                void))
  (test 3 write-bytes #"abc" out)
  (flush-output out)
  (test #"abc" read-bytes 3 r)
  (test 2 write-bytes #"de" out)
  (test #"de" read-bytes 2 r))

(test #t string-port? (open-input-string ""))
(test #t string-port? (open-input-bytes #""))
(test #t string-port? (open-output-bytes))
(test #t string-port? (open-output-string))

;; concurrent close on input fails
(for ([thread (in-list thread-procs)])
  (define-values (i o) (make-pipe))
  (thread (lambda ()
            (sync (system-idle-evt))
            (close-input-port i)))
  (err/rt-test
   (peek-bytes-avail! (make-bytes 10) 0 #f i)
   exn:fail?))

;; concurrent close on input triggers progress
(for ([thread (in-list thread-procs)])
  (define-values (i o) (make-pipe))
  (thread (lambda ()
            (sync (system-idle-evt))
            (close-input-port i)))
  (test 0 peek-bytes-avail! (make-bytes 10) 0 (port-progress-evt i) i))

;; concurrent close on output fails
(for ([thread (in-list thread-procs)])
  (define-values (i o) (make-pipe 4096))
  (thread (lambda ()
            (sync (system-idle-evt))
            (close-output-port o)))
  (err/rt-test
   (let loop ()
     (write-bytes #"hello" o)
     (loop))
   exn:fail?))

;; concurrent close of input unblocks limited output
(for ([thread (in-list thread-procs)])
  (define-values (i o) (make-pipe 4096))
  (define done? #f)
  (thread (lambda ()
            (sync (system-idle-evt))
            (set! done? #t)
            (close-input-port i)))

  ;; Shouldn't get stuck:
  (let loop ()
    (write-bytes #"hello" o)
    (unless done?
      (loop))))

(test '(#t #t #t #t #t #t #t #t #t #t)
      'concurrent-read
      (let ()
        (define-values (i o) (make-pipe 4096))
        (map
         thread-wait
         (for/list ([k (in-range 10)])
           (thread #:pool 'own
                   #:keep 'results
                   (lambda ()
                     (for/and ([j (in-range 1000)])
                       (write-bytes #"a" o)
                       (equal? #"a" (read-bytes 1 i)))))))))

(test 6000
      'concurrent-write
      (let ()
        (define o (open-output-bytes))
        (for-each
         thread-wait
         (for/list ([k (in-range 6)])
           (thread #:pool 'own
                   (lambda ()
                     (for ([j (in-range 1000)])
                       (write-bytes #"a" o))))))
        (bytes-length (get-output-bytes o))))

;; A custom port's lock can be contended at the point where the port's
;; read procedure first redirects to a pipe; the reader must then
;; switch to holding the lock in atomic mode before using the pipe
;; (otherwise, in a parallel thread, the pipe's atomic-mode lock
;; can't be taken)
;; (many iterations are useful only where threads can run in parallel)
(test #t
      'concurrent-redirect-read
      (for/and ([j (in-range (if (eq? 'chez-scheme (system-type 'vm)) 50 5))])
        (define-values (r w) (make-pipe))
        (define in (make-input-port 'redirect
                                    (lambda (bstr) (if (byte-ready? r) r (wrap-evt r (lambda (v) 0))))
                                    (lambda (bstr skip evt)
                                      (define n (peek-bytes-avail!* bstr skip evt r))
                                      (if (eqv? n 0) (wrap-evt r (lambda (v) 0)) n))
                                    void))
        (define done? #f)
        (define contenders
          (for/list ([k 2])
            (thread #:pool 'own
                    (lambda ()
                      (let loop ()
                        (byte-ready? in)
                        (unless done? (loop)))))))
        (define reader
          (thread #:pool 'own
                  #:keep 'results
                  (lambda ()
                    (read-bytes 1 in))))
        (sleep 0.001) ; let contenders run, so the lock is contended
        (write-bytes #"x" w)
        (define ok? (equal? #"x" (sync/timeout 10 (wrap-evt reader thread-wait))))
        (set! done? #t)
        (when ok? ; on failure, contenders may be stuck
          (for-each thread-wait contenders))
        ok?))

;; While the reader switches a custom port's lock to atomic mode, a
;; contender can change how the lock is represented; the reader must
;; notice the change instead of spinning forever
;; (many iterations are useful only where threads can run in parallel)
(test #t
      'concurrent-redirect-read-lock-change
      (let ()
        (define current (box (open-input-bytes #"")))
        (define done? #f)
        (define contenders
          (for/list ([k 8])
            (thread #:pool 'own
                    (lambda ()
                      (let loop ()
                        (byte-ready? (unbox current))
                        (unless done? (loop)))))))
        (define ports (make-channel))
        (define read-done (make-semaphore))
        (define reader
          (thread #:pool 'own
                  (lambda ()
                    (let loop ()
                      (define in (channel-get ports))
                      (when in
                        (read-bytes 1 in)
                        (semaphore-post read-done)
                        (loop))))))
        (define ok?
          (for/and ([j (in-range (if (eq? 'chez-scheme (system-type 'vm)) 1000 50))])
            (define-values (r w) (make-pipe))
            (define in (make-input-port 'redirect
                                        (lambda (bstr) r)
                                        (lambda (bstr skip evt) (peek-bytes-avail!* bstr skip evt r))
                                        void))
            (set-box! current in)
            (channel-put ports in)
            (write-bytes #"x" w)
            (sync/timeout 10 read-done)))
        (set! done? #t)
        (when ok? ; on failure, the reader and contenders may be stuck
          (channel-put ports #f)
          (thread-wait reader)
          (for-each thread-wait contenders))
        (and ok? #t)))

;; A custom input port without a peek procedure gets an internal peek
;; buffer, and the port's read procedure runs without the port's lock
;; held. Check that other threads using the port while a read
;; procedure is running don't lose, duplicate, or misplace bytes.

;; The original report: a read procedure that finds no data waits on
;; an event, but meanwhile `byte-ready?` in another thread has moved
;; data into the port's buffer
(test #"x"
      'no-peek-redirect-after-byte-ready
      (let ()
        (define-values (r w) (make-pipe))
        (define in-read-proc (make-semaphore))
        (define continue (make-semaphore))
        (define in
          (make-input-port 'redirect
                           (lambda (bstr)
                             (cond
                               [(byte-ready? r) r]
                               [else
                                (semaphore-post in-read-proc)
                                (semaphore-wait continue)
                                (wrap-evt r (lambda (v) 0))]))
                           #f
                           void))
        (define reader (thread #:keep 'results (lambda () (read-bytes 1 in))))
        (semaphore-wait in-read-proc) ; the reader has seen an empty pipe
        (write-bytes #"x" w)
        (byte-ready? in) ; moves "x" from the pipe into `in`'s buffer
        (semaphore-post continue) ; the reader now waits on the empty pipe
        (or (sync/timeout 10 (wrap-evt reader thread-wait))
            (begin (kill-thread reader) 'timeout))))

;; Makes a no-peek custom port that reads from a pipe, and returns
;; the port, the pipe's output end, and a `start-paused` function.
;; `(start-paused proc)` calls `(proc in)` in a new thread and
;; returns once that thread is paused in the port's read procedure,
;; which is the next call to the read procedure; the result of
;; `start-paused` is a function that resumes the thread and returns
;; its result, or 'timeout if the thread gets stuck
(define (make-pausable-no-peek-port)
  (define-values (r w) (make-pipe))
  (define pause? #f)
  (define paused (make-semaphore))
  (define resume (make-semaphore))
  (define in
    (make-input-port 'pausable
                     (lambda (bstr)
                       (when pause?
                         (set! pause? #f)
                         (semaphore-post paused)
                         (semaphore-wait resume))
                       (define n (read-bytes-avail!* bstr r))
                       (if (eqv? n 0)
                           (wrap-evt r (lambda (v) 0))
                           n))
                     #f
                     void))
  (define (start-paused proc)
    (set! pause? #t)
    (define t (thread #:keep 'results (lambda () (proc in))))
    (unless (sync/timeout 10 paused)
      (error 'start-paused "thread did not reach the read procedure"))
    (lambda ()
      (semaphore-post resume)
      (or (sync/timeout 10 (wrap-evt t thread-wait))
          (begin (kill-thread t) 'timeout))))
  (values in w start-paused))

;; Reads whatever is available without blocking
(define (read-available n in)
  (define bstr (make-bytes n))
  (define k (read-bytes-avail!* bstr in))
  (if (eof-object? k) k (subbytes bstr 0 k)))

;; `byte-ready?` fills the buffer while a small read (which goes
;; through the buffer) is in the read procedure, and then the read
;; procedure finds nothing more and returns an event
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (read-bytes 1 in))))
  (write-bytes #"x" w)
  (test #t byte-ready? in)
  (test #"x" 'no-peek-small-read-after-byte-ready (finish)))

;; Same, but for a large read that bypasses the buffer; the read may
;; produce only the byte that `byte-ready?` buffered, or more
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (read-available 4096 in))))
  (write-bytes #"xy" w)
  (test #t byte-ready? in)
  (test #t 'no-peek-large-read-after-byte-ready (and (member (finish) '(#"x" #"xy")) #t)))

;; Same, but for a peek
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (peek-bytes 1 0 in))))
  (write-bytes #"x" w)
  (test #t byte-ready? in)
  (test #"x" 'no-peek-peek-after-byte-ready (finish)))

;; Same, but for synchronizing on the port, and with a peek in
;; the other thread
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (eq? in (sync/timeout 5 in)))))
  (write-bytes #"x" w)
  (test #"x" peek-bytes 1 0 in)
  (test #t 'no-peek-sync-after-peek (finish)))

;; A read consumes buffered bytes while a peek beyond the buffer is in
;; the read procedure; the peek must not restore the consumed bytes
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (write-bytes #"ab" w)
  (test #"a" peek-bytes 1 0 in) ; buffers "ab"
  (define finish (start-paused (lambda (in) (peek-bytes 1 2 in))))
  (test #"ab" read-bytes 2 in)
  (write-bytes #"cde" w)
  (test #"e" 'no-peek-read-during-peek (finish))
  (test #"cde" read-available 10 in))

;; Two reads are in the read procedure at the same time; the one that
;; finishes second must add to the buffer instead of replacing it
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (read-bytes 1 in))))
  (write-bytes #"xyz" w)
  (test #"x" read-bytes 1 in) ; buffers "yz"
  (write-bytes #"w" w)
  (test #"y" 'no-peek-read-during-read (finish))
  (test #"zw" read-available 10 in))

;; A peek and a read move through the buffer while a read is in the
;; read procedure, where the read uses the buffer's fast path
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused (lambda (in) (read-bytes 1 in))))
  (write-bytes #"xyz" w)
  (test #"x" peek-bytes 1 0 in) ; buffers "xyz"
  (test (char->integer #\x) read-byte in)
  (test #"y" 'no-peek-fast-read-during-read (finish))
  (test #"z" read-available 10 in))

;; The port is closed while a read is in the read procedure, and
;; then the read procedure produces a byte; the read can either
;; produce the byte or report that the port is closed
(let-values ([(in w start-paused) (make-pausable-no-peek-port)])
  (define finish (start-paused
                  (lambda (in)
                    (with-handlers ([exn:fail? (lambda (exn)
                                                 (if (regexp-match? #rx"closed" (exn-message exn))
                                                     'closed
                                                     (exn-message exn)))])
                      (read-bytes 1 in)))))
  (write-bytes #"x" w)
  (close-input-port in)
  (test #t 'no-peek-close-during-read (and (member (finish) '(closed #"x")) #t))
  ;; port's lock must have been released
  (test #t 'no-peek-close-during-read-unlocked
        (let ([t (thread #:keep 'results (lambda () (port-closed? in)))])
          (or (sync/timeout 10 (wrap-evt t thread-wait))
              (begin (kill-thread t) 'timeout)))))

;; A read procedure's event result can produce a byte count, which
;; means that bytes were written to the read procedure's byte string
(let ()
  (define (make-evt-count-port)
    (define first? #t)
    (make-input-port 'evt-count
                     (lambda (bstr)
                       (cond
                         [first?
                          (set! first? #f)
                          (wrap-evt always-evt (lambda (v) (bytes-set! bstr 0 65) 1))]
                         [else eof]))
                     #f
                     void))
  (let ([in (make-evt-count-port)])
    (test #"A" peek-bytes 1 0 in)
    (test #"A" read-bytes 1 in)
    (test eof read-bytes 1 in))
  (let ([in (make-evt-count-port)])
    (test #"A" read-bytes 1 in)
    (test eof read-bytes 1 in))
  (let ([in (make-evt-count-port)])
    (test #t byte-ready? in)
    (test #"A" read-bytes 1 in)
    (test eof read-bytes 1 in)))

;; A read or peek can already be waiting on the read procedure's event
;; when another thread's `byte-ready?` moves data or an EOF from the
;; underlying source into the port's buffer, or when the port is closed;
;; the waiting thread must notice the change
(define (buffered-custom-port-wakeup read-or-peek
                                     #:nested? [nested? #f]
                                     #:change [change (lambda (in w)
                                                        (write-bytes #"xy" w)
                                                        (byte-ready? in))])
  (define-values (r w) (make-pipe))
  (define polling (make-semaphore))
  (define wait-evt
    (guard-evt (lambda () (semaphore-post polling) never-evt)))
  (define empty-evt
    (if nested? (wrap-evt always-evt (lambda (v) wait-evt)) wait-evt))
  (define in
    (make-input-port 'buffer-wakeup
                     (lambda (bstr)
                       (define n (read-bytes-avail!* bstr r))
                       (if (eqv? n 0) empty-evt n))
                     #f
                     void))
  (define reader (thread #:keep 'results
                         (lambda ()
                           (with-handlers ([exn:fail? (lambda (exn)
                                                        (if (regexp-match? #rx"closed" (exn-message exn))
                                                            'closed
                                                            (exn-message exn)))])
                             (read-or-peek in)))))
  (define result
    (and (sync/timeout 3 polling)
         (sync/timeout 3 (system-idle-evt))
         (change in w)
         (sync/timeout 3 reader)
         (thread-wait reader)))
  (unless result (kill-thread reader))
  result)

(test #"x" buffered-custom-port-wakeup (lambda (in) (read-bytes 1 in)))
;; (the read may produce only the byte that `byte-ready?` buffered, or more)
(test #t buffered-custom-port-wakeup
      (lambda (in)
        (define bstr (make-bytes 4096))
        (define n (read-bytes-avail! bstr in))
        (and (member (subbytes bstr 0 n) '(#"x" #"xy")) #t))
      #:nested? #t)
(test #"y" buffered-custom-port-wakeup (lambda (in) (peek-bytes 1 1 in)))
(test eof buffered-custom-port-wakeup (lambda (in) (read-bytes 1 in))
      #:change (lambda (in w)
                 (close-output-port w)
                 (byte-ready? in)))
(test 'closed buffered-custom-port-wakeup (lambda (in) (read-bytes 1 in))
      #:change (lambda (in w)
                 (close-input-port in)))

;; A bad result from a custom output port's write procedure is an
;; error, but the port remains usable afterward
(for ([bad (list 'not-a-valid-result ; not a valid result
                 100                 ; larger than the supplied string
                 (let-values ([(r w) (make-pipe)]) w))]) ; pipe for non-blocking
  (define bad? #t)
  (define o (make-output-port 'o always-evt
                              (lambda (bstr start end non-block? breakable?)
                                (if bad?
                                    (begin
                                      (set! bad? #f)
                                      bad)
                                    (- end start)))
                              void))
  (err/rt-test/once (if (output-port? bad)
                        (write-bytes-avail* #"a" o)
                        (write-bytes #"a" o))
                    exn:fail:contract?)
  (test 1 write-bytes #"b" o))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Based on the Racket manual...

;; A port with no input...
;; Easy: \scheme{(open-input-bytes #"")}
;; Hard:
(define /dev/null-in 
  (make-input-port 'null
		   (lambda (s) eof)
		   (lambda (skip s progress-evt) eof)
		   void
		   (lambda () never-evt)
		   (lambda (k progress-evt done-evt)
		     (error "no successful peeks!"))))
(test eof read-char /dev/null-in)
(test eof peek-char /dev/null-in)
(test eof read-byte-or-special /dev/null-in)
(test eof peek-byte-or-special /dev/null-in 100)
(test #t evt? (port-progress-evt /dev/null-in))
(test #f sync/timeout 0 (port-progress-evt /dev/null-in))
(err/rt-test (port-commit-peeked 100 (port-progress-evt /dev/null-in) always-evt /dev/null-in)
	     exn:fail?)
(err/rt-test (port-commit-peeked 100 never-evt always-evt /dev/null-in))

;; A port that produces a stream of 1s, but always
;; though an evt:
(let ()
  (define stubborn-infinite-ones
    (make-input-port
     'ones
     (lambda (s)
       (wrap-evt always-evt
                 (lambda (ae)
                   (bytes-set! s 0 (char->integer #\1))
                   1)))
     (lambda (s skip-n progress-evt)
       (wrap-evt always-evt
                 (lambda (ae)
                   (bytes-set! s 0 (char->integer #\1))
                   1)))
     void))
  (test "11111" read-string 5 stubborn-infinite-ones)
  (test "11111" peek-string 5 0 stubborn-infinite-ones)
  (test #t byte-ready? stubborn-infinite-ones)
  (test #t char-ready? stubborn-infinite-ones)
  (test "11111" read-string 5 stubborn-infinite-ones)
  (test stubborn-infinite-ones sync/timeout 0 stubborn-infinite-ones))

;; A port that produces a stream of 1s:
(define infinite-ones 
  (make-input-port
   'ones
   (lambda (s) 
     (bytes-set! s 0 (char->integer #\1)) 1)
   #f
   void))
(test "11111" read-string 5 infinite-ones)

;; An infinite stream of 1s with a specific peek procedure:
(define infinite-ones 
  (let ([one! (lambda (s) 
	        (bytes-set! s 0 (char->integer #\1)) 1)])
    (make-input-port
     'ones
     one!
     (lambda (s skip progress-evt) (one! s))
     void)))
(test "11111" read-string 5 infinite-ones)

;; Now we can peek ahead arbitrarily far:
(test "11111" peek-string 5 (expt 2 5000) infinite-ones)

;; The port doesn't supply procedures to implement progress events:
(test #f port-provides-progress-evts? infinite-ones)
(err/rt-test (port-progress-evt infinite-ones) exn:application:mismatch?)

;; This port produces 0, 1, 2, 0, 1, 2, etc,
;;  but it is not thread-safe, because multiple
;;  threads might read and change n
(define mod3-peeked? #f)
(define mod3-cycle/one-thread
  (let* ([n 2]
	 [mod! (lambda (s delta)
		 (bytes-set! s 0 (+ 48 (modulo (+ n delta) 3)))
                 1)])
    (make-input-port
     'mod3-cycle/not-thread-safe
     (lambda (s)
       (set! n (modulo (add1 n) 3))
       (mod! s 0))
     (lambda (s skip progress-evt)
       (set! mod3-peeked? #t)
       (mod! s (add1 skip)))
     void)))
(test "01201" read-string 5 mod3-cycle/one-thread)
(test #f values mod3-peeked?)
(test "20120" peek-string 5 (sub1 (expt 2 5000)) mod3-cycle/one-thread)

;; Same thing, but thread-safe and kill-safe, and with progress
;; events. Only the server thread touches the stateful part
;; directly. (See the output port examples for a simpler thread-safe
;; example, but this one is more general.)
(define (make-mod3-cycle)
  (define read-req-ch (make-channel))
  (define peek-req-ch (make-channel))
  (define progress-req-ch (make-channel))
  (define commit-req-ch (make-channel))
  (define close-req-ch (make-channel))
  (define closed? #f)
  (define n 0)
  (define progress-sema #f)
  (define (mod! s delta)
    (bytes-set! s 0 (+ 48 (modulo (+ n delta) 3)))
    1)
  (define (remq v l)
    (if (eq? (car l) v)
	(cdr l)
	(cons (car l) (remq v (cdr l)))))
  ;; ----------------------------------------
  ;; The server has a list of outstanding commit requests,
  ;;  and it also must service each port operation (read, 
  ;;  progress-evt, etc.)
  (define (serve commit-reqs response-evts)
    (apply
     sync
     (handle-evt read-req-ch (handle-read commit-reqs response-evts))
     (handle-evt progress-req-ch (handle-progress commit-reqs response-evts))
     (handle-evt commit-req-ch (add-commit commit-reqs response-evts))
     (handle-evt close-req-ch (handle-close commit-reqs response-evts))
     (append
      (map (make-handle-response commit-reqs response-evts) response-evts)
      (map (make-handle-commit commit-reqs response-evts) commit-reqs))))
  ;; Read/peek request: fill in the string and commit
  (define ((handle-read commit-reqs response-evts) r)
    (let ([s (car r)]
	  [skip (cadr r)]
	  [ch (caddr r)]
	  [nack (cadddr r)]
	  [peek? (car (cddddr r))]
	  [progress-evt (cdr (cddddr r))])
      (let ([nothing? (or closed?
			  (and progress-evt
			       (sync/timeout 0 progress-evt)))])
	(unless nothing?
	  (mod! s skip)
	  (unless peek?
	    (commit! 1)))
	;; Add an event to respond:
	(serve commit-reqs
	       (cons (choice-evt nack
				 (channel-put-evt ch (if nothing? 
							 #f
							 (if closed? 0 1))))
		     response-evts)))))
  ;; Progress request: send a peek evt for the current 
  ;;  progress-sema
  (define ((handle-progress commit-reqs response-evts) r)
    (let ([ch (car r)]
	  [nack (cdr r)])
      (unless progress-sema
	(set! progress-sema (make-semaphore (if closed? 1 0))))
      ;; Add an event to respond:
      (serve commit-reqs
	     (cons (choice-evt nack
			       (channel-put-evt
				ch
				(semaphore-peek-evt progress-sema)))
		   response-evts))))
  ;; Commit request: add the request to the list
  (define ((add-commit commit-reqs response-evts) r)
    (serve (cons r commit-reqs) response-evts))
  ;; Commit handling: watch out for progress, in which case
  ;;  the response is a commit failure; otherwise, try
  ;;  to sync for a commit. In either event, remove the
  ;;  request from the list
  (define ((make-handle-commit commit-reqs response-evts) r)
    (let ([k (car r)]
	  [progress-evt (cadr r)]
	  [done-evt (caddr r)]
	  [ch (cadddr r)]
	  [nack (cddddr r)])
      ;; Note: we don't check that k is $\leq$ the sum of
      ;;  previous peeks, because the entire stream is actually
      ;;  known, but we could send an exception in that case.
      (choice-evt
       (handle-evt progress-evt
		   (lambda (x) 
		     (sync nack (channel-put-evt ch #f))
		     (serve (remq r commit-reqs) response-evts)))
       ;; Only create an event to satisfy done-evt if progress-evt
       ;;  isn't already ready.
       ;; Afterward, if progress-evt becomes ready, then this
       ;;  event-making function will be called again.) We know this
       ;;  only because the server control all posts to progress-evt.
       (if (sync/timeout 0 progress-evt)
	   never-evt
	   (handle-evt done-evt
		       (lambda (v)
			 (commit! k)
			 (sync nack (channel-put-evt ch #t))
			 (serve (remq r commit-reqs) response-evts)))))))
  ;; Response handling: as soon as the respondee listerns,
  ;;  remove the response
  (define ((make-handle-response commit-reqs response-evts) evt)
    (handle-evt evt
		(lambda (x)
		  (serve commit-reqs
			 (remq evt response-evts)))))
  ;; Close handling: post the progress sema, if any, and set
  ;;   the \scheme{closed?} flag
  (define ((handle-close commit-reqs response-evts) r)
    (let ([ch (car r)]
	  [nack (cdr r)])
      (set! closed? #t)
      (when progress-sema
	(semaphore-post progress-sema))
      (serve commit-reqs
	     (cons (choice-evt nack
			       (channel-put-evt ch (void)))
		   response-evts))))
  ;; Helper for reads and post-peek commits:
  (define (commit! k)
    (when progress-sema
      (semaphore-post progress-sema)
      (set! progress-sema #f))
    (set! n (+ n k)))
  ;; Start the server thread:
  (define server-thread (thread (lambda () (serve null null))))
  ;; ----------------------------------------
  ;; Client-side helpers:
  (define (req-evt f)
    (nack-guard-evt
     (lambda (nack)
       ;; Be sure that the server thread is running:
       (thread-resume server-thread (current-thread))
       ;; Create a channel to hold the reply:
       (let ([ch (make-channel)])
	 (f ch nack)
	 ch))))
  (define (read-or-peek-evt s skip peek? progress-evt)
    (req-evt (lambda (ch nack)
	       (channel-put read-req-ch (list* s skip ch nack peek? progress-evt)))))
  ;; Make the port:
  (make-input-port 'mod3-cycle
		   ;; Each handler for the port just sends
		   ;;  a request to the server
		   (lambda (s) (read-or-peek-evt s 0 #f #f))
		   (lambda (s skip progress-evt) (read-or-peek-evt s skip #t progress-evt))
		   (lambda () ; close
		     (sync (req-evt
			    (lambda (ch nack)
			      (channel-put progress-req-ch (list* ch nack))))))
		   (lambda () ; progress-evt
		     (sync (req-evt
			    (lambda (ch nack)
			      (channel-put progress-req-ch (list* ch nack))))))
		   (lambda (k progress-evt done-evt)  ; commit
		     (sync (req-evt
			    (lambda (ch nack)
			      (channel-put commit-req-ch
					   (list* k progress-evt done-evt ch nack))))))))

(for ([thread (in-list thread-procs)])
  (let ([mod3-cycle (make-mod3-cycle)])
    (port-progress-evt mod3-cycle)
    (let ([result1 #f]
          [result2 #f])
      (let ([t1 (thread (lambda ()
                          (set! result1 (read-string 5 mod3-cycle))))]
            [t2 (thread (lambda ()
                          (set! result2 (read-string 5 mod3-cycle))))])
        (thread-wait t1)
        (thread-wait t2)
        (test 11 string-length (string-append result1 "," result2))))
    (let ([s (make-bytes 1)]
          [progress-evt (port-progress-evt mod3-cycle)])
      (test 1 peek-bytes-avail! s 0 progress-evt mod3-cycle)
      (test #"1" values s)
      (test #t 
            port-commit-peeked 1 progress-evt (make-semaphore 1)
            mod3-cycle)
      (test #t evt? (sync/timeout 0 progress-evt))
      (test 0 peek-bytes-avail! s 0 progress-evt mod3-cycle)
      (test #f 
            port-commit-peeked 1 progress-evt (make-semaphore 1) 
            mod3-cycle))
    (close-input-port mod3-cycle)))

;; Non-byte port results:
(define infinite-voids
  (make-input-port
   'voids
   (lambda (s) (lambda args 'void))
   (lambda (skip s progress-evt) (lambda args 'void))
   void))
(err/rt-test (read-char infinite-voids) exn:application:mismatch?)
(test 'void read-byte-or-special infinite-voids)
(test 'void read-char-or-special infinite-voids)
(test 'void peek-char-or-special infinite-voids 0)
(test 'special peek-char-or-special infinite-voids 0 'special)
(let ([p (make-input-port
          'voids
          (lambda (s) (lambda args 'void))
          (lambda (skip s progress-evt) (lambda args (error "oops")))
          void)])
  (test 'special peek-char-or-special infinite-voids 0 'special)
  (test 'void read-char-or-special infinite-voids))
(let ([go
       (lambda (get-avail!)
	 (define (get)
	   (if (procedure-arity-includes? get-avail! 1)
	       (get-avail! (make-bytes 10) infinite-voids)
	       (get-avail! (make-bytes 10) 0 #f infinite-voids)))
	 (let ([p (get)])
	   (test #t procedure? p)
	   (test 4 procedure-arity p)
	   (test 'void p 'apple 1 0 1)
	   (err/rt-test (p 'apple 1 0 1) exn:fail:contract?))
	 (let ([p (get)])
	   (err/rt-test (p 'apple 0 0 1))
	   (err/rt-test (p 'apple 1 0 0))
	   (err/rt-test (p 'apple 1 -1 1))))])
  (go read-bytes-avail!)
  (go read-bytes-avail!*)
  (go read-bytes-avail!/enable-break)
  (go peek-bytes-avail!)
  (go peek-bytes-avail!*)
  (go peek-bytes-avail!/enable-break))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Also based on the Racket manual...

(define should-be-breakable? #t)

(define /dev/null-out
  (make-output-port 
   'null
   always-evt
   (lambda (s start end non-block? breakable?)
     (test should-be-breakable? 'breakable breakable?)
     (- end start))
   void
   (lambda (special non-block? breakable?) 
     (test should-be-breakable? 'spec-breakable breakable?)
     #t)
   (lambda (s start end) (wrap-evt
			  always-evt
			  (lambda (x)
			    (- end start))))
   (lambda (special) always-evt)))
(test (void) display "hello" /dev/null-out)
(set! should-be-breakable? #f)
(test 5 write-bytes-avail #"hello" /dev/null-out)
(set! should-be-breakable? #t)
(test #t write-special 'hello /dev/null-out)
(test 5 sync (write-bytes-avail-evt #"hello" /dev/null-out))
(set! should-be-breakable? #f)
(test 5 write-bytes-avail/enable-break #"hello" /dev/null-out)
(test #t write-special-avail* 'hello /dev/null-out)
(parameterize-break #f
  (set! should-be-breakable? #f)
  (test 5 write-bytes-avail/enable-break #"hello" /dev/null-out)
  (test #t write-special-avail* 'hello /dev/null-out)
  (test 5 write-bytes-avail #"hello" /dev/null-out))

(for ([pre? (in-list '(#f #t))])
  (let ()
    (define exe (find-exe))
    (define-values (sp stdout-in stdin-out stderr-in)
      (subprocess #f #f #f exe "-q" "-n"))
    (subprocess-wait sp)
    (when pre?
      ;; write some buffered bytes
      (write-bytes #"ok" stdin-out))
    ;; make sure `write-bytes-avail-evt` doesn't try to buffer
    (err/rt-test/once (sync (write-bytes-avail-evt #"hello" stdin-out))
                      exn:fail:filesystem?)))

;; A wrong number of results must leave the port unlocked and
;; the thread able to block after catching the arity error.
(let ()
  (define out
    (make-output-port 'bad-write always-evt
                      (lambda (bstr start end non-block? breakable?) (values 1 2))
                      void))
  (test 'arity-error values
        (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity-error)])
          (write-bytes #"A" out)))
  (sleep 0.01)
  (close-output-port out))

;; A part that accumulates bytes as characters in a list,
;;  but not in a thread-safe way:
(define accum-list null)
(define accumulator/not-thread-safe
  (make-output-port 
   'accum/not-thread-safe
   always-evt
   (lambda (s start end non-block? breakable?)
     (set! accum-list
           (append accum-list
                   (map integer->char
                        (bytes->list (subbytes s start end)))))
     (- end start))
   void))
(display "hello" accumulator/not-thread-safe)
(test '(#\h #\e #\l #\l #\o) values accum-list)

;; Same as before, but with simple thread-safety:
(define accum-list null)
(define accumulator 
  (let* ([lock (make-semaphore 1)]
	 [lock-peek-evt (semaphore-peek-evt lock)])
    (make-output-port
     'accum
     lock-peek-evt
     (lambda (s start end non-block? breakable?)
       (let loop ()
	 (if (semaphore-try-wait? lock)
	     (begin
	       (set! accum-list
		     (append accum-list
			     (map integer->char
				  (bytes->list (subbytes s start end)))))
	       (semaphore-post lock)
	       (- end start))
	     ;; Cheap strategy: block until the list is unlocked,
	     ;;   then try again
	     (wrap-evt
	      lock-peek
	      (lambda (x) (loop))))))
     void)))
(display "hello" accumulator)
(test '(#\h #\e #\l #\l #\o) values accum-list)

;; A port that transforms data before sending it on
;;  to another port. Atomic writes exploit the
;;  underlying port's ability for atomic writes.
(define (make-latin-1-capitalize port)
  (define (byte-upcase s start end)
    (list->bytes
     (map (lambda (b) (char->integer
		       (char-upcase
			(integer->char b))))
	  (bytes->list (subbytes s start end)))))
  (make-output-port
   'byte-upcase
   ;; This port is ready when the original is ready:
   port
   ;; Writing procedure:
   (lambda (s start end non-block? breakable?)
     (let ([s (byte-upcase s start end)])
       (if non-block?
           (write-bytes-avail* s port)
           (begin
             (display s port)
             (bytes-length s)))))
   ;; Close procedure --- close original port:
   (lambda () (close-output-port port))
   #f
   ;; Write event:
   (and (port-writes-atomic? port)
	(lambda (s start end)
	  (write-bytes-avail-evt (byte-upcase s start end) port)))))
(define orig-port (open-output-string))
(define cap-port (make-latin-1-capitalize orig-port))
(display "Hello" cap-port)
(test "HELLO" get-output-string orig-port)
(test 3 sync (write-bytes-avail-evt #"Bye" cap-port))
(test "HELLOBYE" get-output-string orig-port)

;; Make sure output ports get immutable byte strings
(let ()
  (define i? #f)
  (define p (make-output-port
             'test
             always-evt
             (lambda (bstr start end buffer? enable-break?)
               (set! i? (immutable? bstr))
               (- end start))
             void
             (lambda (v buffer? enable-break?)
               1)
             (lambda (bstr start end)
               (set! i? (immutable? bstr))
               (wrap-evt always-evt (lambda (v) (- end start))))
             (lambda (v)
               (wrap-evt always-evt (lambda (v) 1)))))
  (test 5 write-bytes (bytes-copy #"hello") p)
  (test #t values i?)
  (set! i? #f)
  (test 5 write-bytes #"hello" p)
  (test #t values i?)
  (set! i? #f)
  (test #t evt? (write-bytes-avail-evt #"hello" p))
  (test #t values i?)
  (set! i? #f)
  (test #t evt? (write-bytes-avail-evt (bytes-copy #"hello") p))
  (test #t values i?))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Peeking in a limited pipe extends the limit:

(let-values ([(in out) (make-pipe 3)])
  (test 3 write-bytes-avail #"12345" out)
  (test #f sync/timeout 0 out)
  (test #\1 peek-char in)
  (test out sync/timeout 0 out)
  (test 1 write-bytes-avail #"12345" out)
  (test #f sync/timeout 0 out)
  (test #\1 peek-char in)
  (test 0 write-bytes-avail* #"12345" out)
  (test #\2 peek-char in 1)
  (test 1 write-bytes-avail* #"12345" out)
  (let ([s (make-bytes 6 (char->integer #\-))])
    (test 5 read-bytes-avail! s in)
    (test #"12311-" values s))
  (test 3 values
        (let loop ([n 0])
          (define v (write-bytes-avail* #"1234" out))
          (if (zero? v)
              n
              (loop (+ n v))))))

;; Further test of peeking in a limited pipe (shouldn't get stuck):
(for ([thread (in-list thread-procs)])
  (let-values ([(i o) (make-pipe 50)]
               [(s) (make-semaphore)])
    (define t
      (thread (lambda ()
                (peek-bytes 100 0 i)
                (semaphore-wait s)
                (peek-bytes 200 0 i))))
    (display (make-bytes 100 65) o)
    (sync (system-idle-evt))
    (semaphore-post s)
    (display (make-bytes 100 66) o)
    (sync t)
    (test 'not-stuck values 'not-stuck)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Provide a location proc:

(let ([mk
       (lambda (adjust-locs)
	 (let ([p (open-input-string "Hello\n\n world")])
	   (test #f port-counts-lines? p)
	   (port-count-lines! p)
	   (test #t port-counts-lines? p)
	   (let ([p2 (make-input-port 'with-loc
				      (lambda (s) (read-bytes-avail! s p))
				      (lambda (s skip progress-evt)
					(peek-bytes-avail! s skip progress-evt p))
				      void
				      (lambda () (prot-progress-evt p))
				      (lambda (k progress-evt done-evt)
					(port-commit-peeked k progress-evt done-evt p))
				      (lambda ()
					(let-values ([(line col pos) (port-next-location p)])
					  (adjust-locs line col pos))))])
	     (port-count-lines! p2)
	     p2)))])
  (let ([plain (let ([p (open-input-string "Hello\n\n world 1\n2")])
		 (port-count-lines! p)
		 p)]
	[double (mk (lambda (l c p)
		      (values (* 2 l) (* 2 c) (* 2 p))))]
	[none (mk (lambda (l c p) (values #f #f #f)))]
	[bad (mk (lambda (l c p) #f))])
    (test-values '(1 0 1) (lambda () (port-next-location plain)))
    (test-values '(2 0 2) (lambda () (port-next-location double)))
    (test-values '(#f #f #f) (lambda () (port-next-location none)))
    (err/rt-test (port-next-location bad) exn:fail:contract:arity?)
    
    (test 'Hello read plain)
    (test 'Hello read double)
    (test 'Hello read none)
    (err/rt-test (read bad) exn:fail:contract:arity?)

    (test-values '(1 5 6) (lambda () (port-next-location plain)))
    (test-values '(2 10 12) (lambda () (port-next-location double)))
    (test-values '(#f #f #f) (lambda () (port-next-location none)))
    (err/rt-test (port-next-location bad))

    ;; `set-port-next-location!' should have no effect on custom ports:
    (set-port-next-location! double 1 1 1)
    (test-values '(2 10 12) (lambda () (port-next-location double)))
    (set-port-next-location! none 1 1 1)
    (test-values '(#f #f #f) (lambda () (port-next-location none)))
    (set-port-next-location! bad 1 1 1)
    (err/rt-test (port-next-location bad))

    (let ([stx (read-syntax #f plain)])
      (test 3 syntax-line stx)
      (test 1 syntax-column stx)
      (test 9 syntax-position stx))
    (let ([stx (read-syntax #f double)])
      (test 6 syntax-line stx)
      ;; The next two should be 2 and 18, but the reader
      ;;  actually reads the character first, the subtracts
      ;;  1 from the column and position.
      (test 3 syntax-column stx)
      (test 19 syntax-position stx))
    (let ([stx (read-syntax #f none)])
      (test #f syntax-line stx)
      (test #f syntax-column stx)
      (test #f syntax-position stx))
    (err/rt-test (read-syntax #f bad) exn:fail:contract:arity?)
    
    (test-values '(3 6 14) (lambda () (port-next-location plain)))
    (test-values '(6 12 28) (lambda () (port-next-location double)))
    (test-values '(#f #f #f) (lambda () (port-next-location none)))

    ;; Check `set-port-next-location!':
    (set-port-next-location! plain 100 13 1023)
    (test-values '(100 13 1023) (lambda () (port-next-location plain)))
    (let ([stx (read-syntax #f plain)])
      (test 100 syntax-line stx)
      (test 14 syntax-column stx)
      (test 1024 syntax-position stx))
    (let ([stx (read-syntax #f plain)])
      (test 101 syntax-line stx)
      (test 0 syntax-column stx)
      (test 1026 syntax-position stx))))

;; Test provided by @wcs4217
(let ([p (open-input-bytes #"\rx\ny")])
  (port-count-lines! p)
  (test-values '(1 0 1) (lambda () (port-next-location p)))
  (test #\return read-char p)
  (test-values '(2 0 2) (lambda () (port-next-location p)))
  (test #\x read-char p)
  (test-values '(2 1 3) (lambda () (port-next-location p)))
  (test #\newline read-char p)
  (test-values '(3 0 4) (lambda () (port-next-location p)))
  (test #\y read-char p)
  (test-values '(3 1 5) (lambda () (port-next-location p)))
  (test eof read-char p)
  (test-values '(3 1 5) (lambda () (port-next-location p))))

(let ([p (open-input-bytes #"\rx\ny")])
  (port-count-lines! p)
  (test-values '(1 0 1) (lambda () (port-next-location p)))
  (test #"\rx" read-bytes 2 p)
  (test-values '(2 1 3) (lambda () (port-next-location p)))
  (test #\newline read-char p)
  (test-values '(3 0 4) (lambda () (port-next-location p)))
  (test #\y read-char p)
  (test-values '(3 1 5) (lambda () (port-next-location p)))
  (test eof read-char p)
  (test-values '(3 1 5) (lambda () (port-next-location p))))

;; more port location tessting
(let ()
  (define-values (i o) (make-pipe))
  (port-count-lines! i)
  (port-count-lines! o)
  (define (next-location p)
    (define-values (line col pos) (port-next-location p))
    (list line col pos))
  (test '(1 0 1) next-location i)
  (test '(1 0 1) next-location o)

  (write-bytes #"a" o)
  (test '(1 1 2) next-location o)
  (write-bytes #"\n b" o)
  (test '(2 2 5) next-location o)

  (test #"a" read-bytes 1 i)
  (test '(1 1 2) next-location i)
  (test #"\n" read-bytes 1 i)
  (test '(2 0 3) next-location i)
  (test #" b" read-bytes 2 i)
  (test '(2 2 5) next-location i)

  (write-bytes #"x\r" o)
  (test '(3 0 7) next-location o)
  (write-bytes #"\n" o)
  (test '(3 0 7) next-location o)
  (write-bytes #"!" o)
  (test '(3 1 8) next-location o)

  (test #"x\r" read-bytes 2 i)
  (test '(3 0 7) next-location i)
  (test #"\n!" read-bytes 2 i)
  (test '(3 1 8) next-location i)

  (write-string "e\u300" o)
  (test '(3 3 10) next-location o)
  (test #"e" read-bytes 1 i)
  (test '(3 2 9) next-location i)
  (test #"\314" read-bytes 1 i)
  (test '(3 3 10) next-location i) ; tentatively incremented mid-UTF-8
  (test #"\200" read-bytes 1 i)
  (test '(3 3 10) next-location i)  ; UTF-8 concluded

  (write-string "!" o)
  (test '(3 4 11) next-location o)
  (test #"!" read-bytes 1 i)
  (test '(3 4 11) next-location i)

  (write-string "\r" o)
  (test '(4 0 12) next-location o)
  (test #"\r" read-bytes 1 i)
  (test '(4 0 12) next-location i)

  (write-string "\n" o)
  (test '(4 0 12) next-location o)
  (test #"\n" read-bytes 1 i)
  (test '(4 0 12) next-location i)

  (write-string "." o)
  (test '(4 1 13) next-location o)
  (test #"." read-bytes 1 i)
  (test '(4 1 13) next-location i)

  (write-string "app\u03BBe" o)
  (test '(4 6 18) next-location o)
  (test "app\u03BBe" read-string 5 i)
  (test '(4 6 18) next-location i)

  (void))

(let ()
  (define i (open-input-string "\u0019\u0000\u000E"))
  (port-count-lines! i)
  (define (next-location p)
    (define-values (line col pos) (port-next-location p))
    (list line col pos))

  (test '(1 0 1) next-location i)
  (test "\u0019\u0000\u000E" read-string 3 i)
  (test '(1 3 4) next-location i))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;  Check that if the initial commit thread is killed, then
;;  another commit thread is broken, that the second doesn't
;;  assume that the initial commit thread is still there:

(for ([thread (in-list thread-procs)])
  (define-values (r w) (make-pipe))
  (define ch (make-channel))
  (display "hi" w)
  (peek-byte r)
  (let ([t (thread (lambda ()
		     (port-commit-peeked 1 (port-progress-evt r) ch r)))])
    (sync (system-idle-evt))
    (let ([t2
	   (thread (lambda ()
		     (port-commit-peeked 1 (port-progress-evt r) ch r)))])
      (sync (system-idle-evt))
      (test #t thread-running? t)
      (test #t thread-running? t2)
      (thread-suspend t2)
      (break-thread t2)
      (kill-thread t)
      (thread-resume t2)
      (sleep)))
  (test (char->integer #\h) peek-byte r))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Make sure that a thread blocked in a commit can give up a port
;; so that another thread can make progress

(for ([thread (in-list thread-procs)])
  (define-values (in out) (make-pipe))
  (write-bytes #"abc" out)
  (define a (thread (lambda ()
                      (peek-byte in)
                      (port-commit-peeked 1 (port-progress-evt in) (make-semaphore) in))))
  (sync (system-idle-evt))
  (define ch (make-channel))
  (thread (lambda () (channel-put ch (peek-byte in))))
  (test (char->integer #\a) sync ch)
  (test (char->integer #\a) read-byte in)
  (thread-wait a))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;  Check that breaks are enabled properly:

(let ([try
       (lambda (read-char)
	 (let ([p (make-input-port
		   'test
		   (lambda (bstr) never-evt)
		   (lambda (bstr skip-count progress-evt) never-evt)
		   void)])
	   (let ([t (thread (lambda () (with-handlers ([exn:break? void])
					 (read-char p))))])
	     (sync (system-idle-evt))
	     (break-thread t)
	     (sync (system-idle-evt))
	     (test #f thread-running? t))))])
  (try sync)
  (try sync/enable-break)
  (parameterize-break #f (try sync/enable-break))
  (try read-char)
  (try peek-char)
  (try (lambda (x) (read-bytes-avail! (make-bytes 10) x)))
  (try (lambda (x) (read-bytes-avail!/enable-break (make-bytes 10) x)))
  (parameterize-break 
   #f 
   (try (lambda (x) (read-bytes-avail!/enable-break (make-bytes 10) x)))))

;; Check nonblock? and break? interaction (again):
(let ()
  (define status '())
  (define p (make-output-port
             'p
             always-evt
             (lambda (bstr start end nonblock? break?)
               (set! status (list nonblock? break? (break-enabled)))
               (- end start))
             void
             (lambda (v nonblock? break?)
               (set! status (list 'special nonblock? break? (break-enabled)))
               #t)))
  (write-bytes #"hi" p)
  (test '(#f #t #f) values status)
  (parameterize-break
   #f
   (write-bytes #"hi" p))
  (test '(#f #f #f) values status)
  (write-bytes-avail #"hi" p)
  (test '(#t #f #f) values status)
  (write-bytes-avail* #"hi" p)
  (test '(#t #f #f) values status)
  (write-special 'any p)
  (test '(special #f #t #f) values status)
  (write-special-avail* 'any p)
  (test '(special #t #f #f) values status))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Check port shortcuts for `make-input-port' and `make-output-port'

(for ([thread (in-list thread-procs)])
  (let-values ([(i o) (make-pipe 5)])
    (define i2 (make-input-port
                (object-name i)
                i
                i
                void))
    (define o2 (make-output-port
                (object-name o)
                o
                o
                void))
    (test #f sync/timeout 0 i2)
    (test o2 sync/timeout 0 o2)
    (write-bytes #"01234" o2)
    (test #f sync/timeout 0 o2)
    (test i2 sync/timeout 0 i2)
    (test #"01234" read-bytes 5 i2)
    (test 0 read-bytes-avail!* (make-bytes 3) i2)
    (thread (lambda () 
              (sync (system-idle-evt))
              (write-bytes #"5" o2)))
    (test #\5 read-char i2)
    (let ([s (make-bytes 6)])
      (thread (lambda () 
                (sync (system-idle-evt))
                (test 5 write-bytes-avail #"6789ab" o2)))
      (test 5 read-bytes-avail! s i2)
      (test #"6789a\0" values s))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Check that an uncooperative output port doesn't keep breaks
;; disabled too long:

(for ([thread (in-list thread-procs)])
  (test 'ok
        'stuck-port
        (let ([p (make-output-port 'stumper
                                   always-evt
                                   (lambda args
                                     never-evt)
                                   void)]
              [t (current-thread)])
          (thread (lambda () 
                    (sync (system-idle-evt))
                    (break-thread t)))
          (with-handlers ([exn:break? (lambda (exn) 'ok)])
            (write-byte 0 p)))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Test port-commit-peeked and position counting

(let ([check
       (lambda (in [d 0] [first-three-bytes #"123"] [char-len 3])
         (test d file-position in)
         (test d file-position* in)
         (let-values ([(l c p) (port-next-location in)])
           (test p add1 d)
           (test first-three-bytes peek-bytes 3 0 in)
           (test d file-position in)
           (let-values ([(l2 c2 p2) (port-next-location in)])
             (test (list l c p) list l2 c2 p2))
           (port-commit-peeked 3 (port-progress-evt in) always-evt in)
           (test (+ d 3) file-position in)
           (let-values ([(l2 c2 p2) (port-next-location in)])
             (test (list l (and c (+ c char-len)) (+ p (if c char-len 3))) 
                   list l2 c2 p2))
           (test #\4 read-char in)))])
  (define (check-all count-lines!)
    (let ()
      (define s (open-input-string "12345"))
      (count-lines! s)
      (check s))
    (let ()
      (define s (open-input-string "012345"))
      (count-lines! s)
      (read-byte s)
      (check s 1))
    (let ()
      (define s (open-input-string "1\u03BB45"))
      (count-lines! s)
      (check s 0 (string->bytes/utf-8 "1\u3BB") 2))
    (let ()
      (define-values (in out) (make-pipe))
      (display "12345" out)
      (count-lines! in)
      (check in))
    (let ()
      (call-in-temporary-directory
       (lambda ()
         (with-output-to-file "tmp8" 
           #:exists 'truncate/replace
           (lambda () (display "12345")))
         (define in (open-input-file "tmp8"))
         (count-lines! in)
         (check in)
         (close-input-port in)
         (delete-file "tmp8")))))
  (check-all void)
  (check-all port-count-lines!))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; attempting to read from or write to a closed byte-string port

(let ()
  (define (check proc)
    (define p (open-input-bytes #"x"))
    (close-input-port p)
    (err/rt-test (proc p) exn:fail? #rx"closed")
    (err/rt-test (proc p)  (lambda (e) (not (exn:fail:contract? e)))))
  (check read-byte)
  (check peek-byte)
  (check (lambda (p) (peek-byte p 10)))
  (check (lambda (p) (read-bytes 10 p)))
  (check read-char)
  (check read-char-or-special)
  (check peek-char)
  (check (lambda (p) (read-string 10 p)))
  (check read)
  (check (lambda (p) (read-syntax (object-name p) p))))

(let ()
  (define (check proc)
    (define p (open-output-bytes))
    (close-output-port p)
    (err/rt-test (proc p) exn:fail? #rx"closed")
    (err/rt-test (proc p) (lambda (e) (not (exn:fail:contract? e)))))
  (check (lambda (p) (write-byte 10 p)))
  (check (lambda (p) (write-bytes #"hello" p)))
  (check (lambda (p) (write-char #\x p)))
  (check (lambda (p) (write-string "hello" p)))
  (check flush-output))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; port-closed events

(for ([thread (in-list thread-procs)])
  (define-values (i o) (make-pipe))
  (define ic (port-closed-evt i))
  (define oc (port-closed-evt o))
  (test #f sync/timeout 0 ic oc)
  (define t (thread (lambda () (sync ic))))
  (sync (system-idle-evt))
  (test #f sync/timeout 0 ic oc t)
  (close-input-port i)
  (test t sync t)
  (test ic sync/timeout 0 ic oc)
  (test #f sync/timeout 0 oc)
  (define t2 (thread (lambda () (sync oc))))
  (sync (system-idle-evt))
  (test #f sync/timeout 0 oc t2)
  (close-output-port o)
  (test t2 sync t2)
  (test oc sync/timeout 0 oc))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eof should not advance port position

(let ()
  (define (check read-byte)
    (define-values (i o) (make-pipe))
    (test 0 file-position i)
    (write-byte 10 o)
    (close-output-port o)
    (test 0 file-position i)
    (test 10 read-byte i)
    (test 1 file-position i)
    (test eof read-byte i)
    (test 1 file-position i))
  (check read-byte)
  (check (lambda (i) 
           (define c (read-char i))
           (if (char? c)
               (char->integer c)
               c))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let* ([p (open-input-bytes #"123")]
       [p2 (make-input-port
            (object-name p)
            p
            p
            void
            #f #f #f void
            #f)])
  (test #f file-position* p2)
  (test #\1 read-char p2)
  (test #f file-position* p2)
  (err/rt-test (file-position p2) exn:fail:filesystem?))

;; a file position too large for the OS
(let ([fn (make-temporary-file)])
  (call-with-output-file fn #:exists 'truncate
    (lambda (o)
      (err/rt-test (file-position o (expt 2 64)) exn:fail:contract? #rx"too large")))
  (call-with-input-file fn
    (lambda (i)
      (err/rt-test (file-position i (expt 10 400)) exn:fail:contract? #rx"too large")))
  (delete-file fn))

(let ([i (open-input-bytes #"")])
  (test i sync/timeout 0 i)
  (test i sync/timeout #f i)
  (test #t byte-ready? i)
  (test #t char-ready? i))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Text mode, file positions, and buffers

(let ()
  (define path (make-temporary-file "test~a.txt"))

  (define ofile (open-output-file path #:mode 'text #:exists 'replace))
  (fprintf ofile "abc\ndef\nghi\n")
  (test 'block file-stream-buffer-mode ofile)
  (test (void) file-stream-buffer-mode ofile 'line)
  (test 'line file-stream-buffer-mode ofile)
  (close-output-port ofile)

  (test (if (eq? 'windows (system-type))
            #"abc\r\ndef\r\nghi\r\n"
            #"abc\ndef\nghi\n")
        call-with-input-file path (lambda (i) (read-bytes 100 i)))

  (for ([i '(none block)])
    (define ifile (open-input-file path #:mode 'text))
    (file-stream-buffer-mode ifile)
    (test "abc" read-line ifile)
    (define pos (file-position ifile))
    (test "def" read-line ifile)
    (file-position ifile pos)
    (test "def" read-line ifile)
    (close-input-port ifile))

  (let* ([bs (call-with-input-file path
	       #:mode 'text 
	       (lambda (p) (read-bytes (file-size path) p)))])
    ;; Check text-mode conversion at every boundary:
    (for ([i (in-range (add1 (bytes-length bs)))])
	 (define p (open-input-file path #:mode 'text))
	 (file-stream-buffer-mode p 'none)
	 (define a (read-bytes i p))
	 (define b (read-bytes (- (bytes-length bs) i) p))
	 (test #t eof-object? (read-byte p))
	 (close-input-port p)
	 (test bs bytes-append a b)))

  (delete-file path))

;; Check `file-position`, OS-level pipes, and peek
(when (and (memq (system-type) '(unix macosx))
           (file-exists? "/bin/cat"))
  (define-values (sp stdout-in stdin-out stderr-in) (subprocess #f #f #f "/bin/cat"))
  (write-bytes #"abcd\n" stdin-out)
  (close-output-port stdin-out)
  (test 0 file-position stdout-in)
  (test #"abc" peek-bytes 3 0 stdout-in)
  (test 0 file-position stdout-in)
  (test #\a read-char stdout-in)
  (test 1 file-position stdout-in)
  (close-input-port stdout-in)
  (close-input-port stderr-in)
  (subprocess-wait sp))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Check reader error-message formatting for a struct port

(let ()
  (define-struct wrapper (other port)
    #:property prop:input-port 1)
  (err/rt-test
   (read (wrapper #f
                  (make-input-port "wrapped"
                                   (lambda (bstr)
                                     (bytes-set! bstr 0 (char->integer #\)))
                                     1)
                                   (lambda (bstr d evt)
                                     (bytes-set! bstr 0 (char->integer #\)))
                                     1)
                                   void)))
   exn:fail:read?))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Check whether `read` counts correctly
;; (because `read` may cheat internally with a private "unget")

(let ()
  (define p 
    (let ([in (open-input-string "(…)abcdef")])
      (make-input-port
       "unicode"
       (lambda (s)
         (read-bytes-avail!* s in))
       (lambda (s skip default)
         (peek-bytes-avail!* s skip #f in))
       void
       #f
       #f
       #f
       void
       1)))

  (test 0 file-position p)
  (void (read p))
  (test 5 file-position p)
  (test  "abcde" read-string 5 p))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Check that lines, columns, and positions stay at #f when set to #f

(let ()
  (define (check-srcloc line col pos)
    (define stx-port (open-input-string "A\n B"))
    (port-count-lines! stx-port)
    (set-port-next-location! stx-port line col pos)
    (define a (read-syntax #f stx-port))
    (define b (read-syntax #f stx-port))
    (test line syntax-line a)
    (test col syntax-column a)
    (test pos syntax-position a)
    (test (and line (add1 line)) syntax-line b)
    (test (and col 1) syntax-column b)
    (test (and pos (+ 3 pos)) syntax-position b))
  (check-srcloc #f #f #f)
  (check-srcloc #f #f 29)
  (check-srcloc 1 #f 29)
  (check-srcloc #f 3 29)
  (check-srcloc #f 3 #f)
  (check-srcloc 1 3 29))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Regression test for interaction of `read-line`, "\r\n", and
;; input buffering

(let ()
  (define f1 (make-temporary-file "line-feed1~a.txt"))
  (define f2 (make-temporary-file "line-feed2~a.txt"))

  (define p1 (open-output-file f1 #:exists 'truncate))
  (define p2 (open-output-file f2 #:exists 'truncate))

  (define (write-prefix p)
    (for ([i 1364])
      (write-bytes #"x\r\n" p)))

  (write-prefix p1)
  (write-prefix p2)
  (write-bytes #"\r\ny\r\ny\r\n" p1)
  (write-bytes #"y\r\ny\r\ny\r\n" p2)

  (close-output-port p1)
  (close-output-port p2)

  (define (count f)
    (call-with-input-file f
                          (lambda (in)
                            (let loop ()
                              (define v (read-line in 'any))
                              (if (eof-object? v)
                                  0
                                  (add1 (loop)))))))

  (test 1367 count f1)
  (test 1367 count f2)

  (delete-file f1)
  (delete-file f2))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Regression test for peek-string! issue #4156.

(let ()
  (define in (open-input-string "hello"))
  (define str (make-string 10))
  (test 5 peek-string! str 0 in)
  (test "hello" substring str 0 5))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(parameterize ([current-input-port (open-input-nowhere)])
  (test eof read)
  (test eof read-char)
  (test eof read-byte)
  (test eof read-line)
  (test eof read-char-or-special))

(test 'nowhere object-name (open-input-nowhere))
(test 'apple   object-name (open-input-nowhere 'apple))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(for ([poll-proc (in-list (list
                           (lambda (i)
                             (byte-ready? i))
                           (lambda (i)
                             (peek-bytes-avail!* (make-bytes 1) 0 #f i))))])
  (define peeked? #f)
  (define polled? #f)
  (define i
    (make-input-port
     'test
     (lambda (bstr)
       never-evt)
     (lambda (bstr skip evt)
       (set! peeked? #t)
       (poll-guard-evt
        (lambda (poll?)
          (when poll?
            (set! polled? #t))
          (wrap-evt always-evt (lambda (v) 0)))))
     void))
  ;; should trigger a poll on an evt:
  (poll-proc i)
  (test #t values peeked?)
  (test #t values polled?))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Concurrent peeks and progress evts on a TCP port, where
;; (in BC) a peek is implemented by reading and saving bytes

(require "net-available.rkt")
(when (tcp-localhost-available?)
  (define (call-with-tcp-input proc)
    (define l (tcp-listen 0 5 #t))
    (define-values (la lp pa pp) (tcp-addresses l #t))
    (define-values (ci co) (tcp-connect "localhost" lp))
    (define-values (i o) (tcp-accept l))
    (proc i co)
    (close-input-port ci)
    (close-output-port co)
    (close-input-port i)
    (close-output-port o)
    (tcp-close l))

  ;; send, and then give the bytes time to arrive and be noticed
  (define (send bstr co)
    (write-bytes bstr co)
    (flush-output co)
    (sleep 0.05)
    (sync (system-idle-evt)))

  ;; two threads peek the same bytes while they arrive in pieces
  (call-with-tcp-input
   (lambda (i co)
     (define (peeker)
       (define buf (make-bytes 2))
       (define t (thread
                  (lambda ()
                    (let loop ([pos 0])
                      (when (< pos 2)
                        (loop (+ pos (peek-bytes-avail! buf pos #f i pos))))))))
       (lambda () (and (sync t) buf)))
     (define a (peeker))
     (define b (peeker))
     (sync (system-idle-evt))
     (send #"a" co)
     (send #"XY" co)
     (test #"aX" a)
     (test #"aX" b)
     (test #"aXY" read-bytes 3 i)))

  ;; same, but each thread's peek spans multiple arrivals
  (call-with-tcp-input
   (lambda (i co)
     (define (peeker)
       (define got #f)
       (define t (thread (lambda () (set! got (peek-bytes 3 0 i)))))
       (lambda () (and (sync t) got)))
     (define a (peeker))
     (define b (peeker))
     (sync (system-idle-evt))
     (for ([c (in-bytes #"abcde")])
       (send (bytes c) co))
     (test #"abc" a)
     (test #"abc" b)
     (test #"abcde" read-bytes 5 i)))

  ;; a peek with a progress evt must not deliver bytes that follow
  ;; the progress; thread `T` peeks with a progress evt, `V` peeks
  ;; without one, and `C` consumes bytes, and the order of thread
  ;; creation can affect which one sees newly arrived bytes first
  (for ([order (in-list '((T V C) (T C V) (V T C) (V C T) (C T V) (C V T)))])
    (call-with-tcp-input
     (lambda (i co)
       (define progress-evt (port-progress-evt i))
       (define buf (make-bytes 4))
       (define n #f)
       (define ts
         (for/list ([who (in-list order)])
           (thread
            (case who
              [(T) (lambda ()
                     (set! n (peek-bytes-avail! buf 0 progress-evt i)))]
              [(V) (lambda ()
                     (peek-bytes-avail! (make-bytes 6) 0 #f i))]
              [(C) (lambda ()
                     (peek-bytes-avail! (make-bytes 1) 0 #f i)
                     (read-bytes 2 i))]))))
       (sync (system-idle-evt))
       (send #"abcdef" co)
       (for ([t (in-list ts)])
         (test t sync t))
       (test progress-evt sync/timeout 0 progress-evt)
       ;; either progress came first, or the peek got bytes from the start
       (test #t `(peek-vs-progress ,order ,n ,buf)
             (and n (equal? (subbytes buf 0 n) (subbytes #"abcd" 0 n)))))))

  ;; reading previously peeked bytes is progress
  (call-with-tcp-input
   (lambda (i co)
     (send #"abcdef" co)
     (for ([n (in-list '(1 2))])
       (test n bytes-length (peek-bytes n 0 i))
       (let ([progress-evt (port-progress-evt i)])
         (test #f sync/timeout 0 progress-evt)
         (test 1 bytes-length (read-bytes 1 i))
         (test progress-evt sync/timeout 0 progress-evt))
       (let ([progress-evt (port-progress-evt i)])
         (test #f sync/timeout 0 progress-evt)
         (test #t byte? (read-byte i))
         (test progress-evt sync/timeout 0 progress-evt)))))

  ;; a thread that is blocked on a read or peek must notice when a
  ;; non-blocking peek in another thread gets newly arrived bytes
  ;; first, since the socket itself has nothing more to deliver
  (for ([get (in-list (list (lambda (i) (peek-bytes 1 0 i))
                            (lambda (i) (read-bytes 1 i))
                            (lambda (i) (bytes (read-byte i)))
                            (lambda (i) (bytes (peek-byte i)))
                            (lambda (i) (string->bytes/utf-8 (string (read-char i))))))])
    (call-with-tcp-input
     (lambda (i co)
       (define got #f)
       (define t (thread (lambda () (set! got (get i)))))
       (sync (system-idle-evt))
       (write-bytes #"x" co)
       (flush-output co)
       ;; try to get the byte here before `t` is woken up
       (let loop ()
         (unless (or (thread-dead? t)
                     (eqv? 1 (peek-bytes-avail!* (make-bytes 1) 0 #f i)))
           (loop)))
       (test t sync t)
       (test #"x" values got))))

  ;; a peek that is blocked with a progress evt must notice progress
  ;; that is made by reading previously peeked bytes
  (call-with-tcp-input
   (lambda (i co)
     (send #"ab" co)
     (test #"ab" peek-bytes 2 0 i)
     (define progress-evt (port-progress-evt i))
     (define n #f)
     (define t (thread (lambda ()
                         (set! n (peek-bytes-avail! (make-bytes 1) 2 progress-evt i)))))
     (sync (system-idle-evt))
     (test 97 read-byte i)
     (test t sync t)
     (test 0 values n)
     (test progress-evt sync/timeout 0 progress-evt)))

  ;; when multiple threads try to commit, one thread (in BC) can be
  ;; responsible for completing a commit for another thread, and
  ;; breaking or killing the former must not lose the latter's commit
  ;; after its evt is selected; thread `A` is stuck trying to commit
  ;; when thread `C` starts its commit
  (for* ([stop-thread (in-list (list void break-thread kill-thread))]
         [mode (in-list '(channel semaphore))])
    (call-with-tcp-input
     (lambda (i co)
       (send #"0123456789" co)
       (test #"01234567" peek-bytes 8 0 i)
       (define a
         (thread (lambda ()
                   (with-handlers ([exn:break? void])
                     (port-commit-peeked 4 (port-progress-evt i) (make-semaphore) i)))))
       (sync (system-idle-evt))
       (define ch (make-channel))
       (define sema (make-semaphore))
       (define committed? #f)
       (define c
         (thread (lambda ()
                   (set! committed?
                         (port-commit-peeked 4 (port-progress-evt i)
                                             (case mode
                                               [(channel) (channel-put-evt ch 'c)]
                                               [(semaphore) sema])
                                             i)))))
       (sync (system-idle-evt))
       ;; select `C`'s evt, and then stop `A` before it can run again
       (define got
         (case mode
           [(channel) (sync ch)]
           [(semaphore) (semaphore-post sema) 'c]))
       (stop-thread a)
       (test 'c values got)
       (test c sync c)
       (test #t values committed?)
       (test a sync a)
       (test #"4567" peek-bytes 4 0 i)))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Concurrent reads and peeks on an OS-level pipe, where threads
;; may have to wait in a different way than for a TCP port

(when (and (memq (system-type) '(unix macosx))
           (file-exists? "/bin/cat"))
  (define-values (sp stdout-in stdin-out stderr-in) (subprocess #f #f #f "/bin/cat"))
  (define i stdout-in)

  ;; multiple threads blocked on a peek of the same byte
  (let ()
    (define (peeker get)
      (define got #f)
      (define t (thread (lambda () (set! got (get)))))
      (lambda () (and (sync t) got)))
    (define a (peeker (lambda () (peek-bytes 1 0 i))))
    (define b (peeker (lambda () (peek-bytes 1 0 i))))
    (define c (peeker (lambda () (bytes (peek-byte i)))))
    (sync (system-idle-evt))
    (write-bytes #"x" stdin-out)
    (flush-output stdin-out)
    (test #"x" a)
    (test #"x" b)
    (test #"x" c)
    (test #"x" read-bytes 1 i))

  ;; a blocked thread versus a non-blocking peek in another thread
  (for ([get (in-list (list (lambda () (peek-bytes 1 0 i))
                            (lambda () (read-bytes 1 i))
                            (lambda () (bytes (read-byte i)))))])
    (define got #f)
    (define t (thread (lambda () (set! got (get)))))
    (sync (system-idle-evt))
    (write-bytes #"y" stdin-out)
    (flush-output stdin-out)
    (let loop ()
      (unless (or (thread-dead? t)
                  (eqv? 1 (peek-bytes-avail!* (make-bytes 1) 0 #f i)))
        (loop)))
    (test t sync t)
    (test #"y" values got)
    ;; consume the byte if it was only peeked
    (when (eqv? 1 (peek-bytes-avail!* (make-bytes 1) 0 #f i))
      (test #"y" read-bytes 1 i)))

  ;; progress via previously peeked bytes
  (let ()
    (write-bytes #"ab" stdin-out)
    (flush-output stdin-out)
    (test #"ab" peek-bytes 2 0 i)
    (define progress-evt (port-progress-evt i))
    (define n #f)
    (define t (thread (lambda ()
                        (set! n (peek-bytes-avail! (make-bytes 1) 2 progress-evt i)))))
    (sync (system-idle-evt))
    (test 97 read-byte i)
    (test t sync t)
    (test 0 values n))

  (close-output-port stdin-out)
  (test #"b" read-bytes 1 i)
  (test eof read-bytes 1 i)
  (close-input-port stdout-in)
  (close-input-port stderr-in)
  (subprocess-wait sp))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Regression check for commit peeked in a parallel thread
;; in a simple case that takes a shortcut

(for ([thread (in-list thread-procs)])
  (let ([done? #f])
    (define (work)
      (define-values (r w) (make-pipe))
      (write-bytes #"hello" w)
      (peek-bytes 5 0 r)
      (port-commit-peeked 5 (port-progress-evt r) always-evt r)
      (set! done? #t))
    (thread-wait (thread work))
    (test #t values done?)))

;; ----------------------------------------
;; Synchronizing on a custom port calls the port's read or peek
;; procedure, which can raise an exception

(let ()
  (define (check-boom thunk)
    (err/rt-test (thunk) (lambda (exn) (regexp-match? #rx"boom" (exn-message exn))))
    ;; make sure that the exception didn't leave us in atomic mode,
    ;; in which case the `sleep` would fail
    (sleep 0.01))
  (define (make-boom-read-port) (make-input-port 'i (lambda (bstr) (error "boom")) #f void))
  (define (make-boom-peek-port) (make-input-port 'i (lambda (bstr) 0) (lambda (bstr skip evt) (error "boom")) void))
  (check-boom (lambda () (sync (make-boom-read-port))))
  (check-boom (lambda () (sync/timeout 0 (make-boom-read-port))))
  (check-boom (lambda () (sync (make-boom-peek-port))))
  (check-boom (lambda () (sync/timeout 0 (make-boom-peek-port))))
  (test #f sync/timeout 0.01 (make-input-port 'i (lambda (bstr) 0) #f void))
  (test #f sync/timeout 0.01 (make-input-port 'i (lambda (bstr) 0) (lambda (bstr skip evt) 0) void)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-*/peek-* must reject immutable destination buffers
;;
;; These procedures write into the destination buffer, so the
;; destination must be mutable. `bytes-copy!' and `string-copy!'
;; already enforce the same contract; the read/peek family did not.
;; The check must happen before the port is touched, so a rejected
;; call neither mutates the buffer nor consumes input.

(let ()
  (define (immutable-b) (bytes->immutable-bytes (bytes 97 98 99 100)))
  (define (immutable-s) (string->immutable-string (string #\a #\b #\c #\d)))

  (define (reject-bytes call)
    (let ([b (immutable-b)] [in (open-input-bytes #"ZZ")])
      (err/rt-test (call b in) exn:fail:contract? #rx"immutable")
      (test #"abcd" b) ; buffer unchanged
      (test #"ZZ" (read-bytes 2 in)))) ; input not consumed

  (define (reject-string call)
    (let ([s (immutable-s)] [in (open-input-string "ZZ")])
      (err/rt-test (call s in) exn:fail:contract? #rx"immutable")
      (test "abcd" s) ; buffer unchanged
      (test "ZZ" (read-string 2 in)))) ; input not consumed

  (reject-bytes (lambda (b in) (read-bytes! b in 0 2)))
  (reject-bytes (lambda (b in) (read-bytes-avail! b in 0 2)))
  (reject-bytes (lambda (b in) (read-bytes-avail!* b in 0 2)))
  (reject-bytes (lambda (b in) (read-bytes-avail!/enable-break b in 0 2)))
  (reject-bytes (lambda (b in) (peek-bytes! b 0 in 0 2)))
  (reject-bytes (lambda (b in) (peek-bytes-avail! b 0 #f in 0 2)))
  (reject-bytes (lambda (b in) (peek-bytes-avail!* b 0 #f in 0 2)))
  (reject-bytes (lambda (b in) (peek-bytes-avail!/enable-break b 0 #f in 0 2)))
  (reject-string (lambda (s in) (read-string! s in 0 2)))
  (reject-string (lambda (s in) (peek-string! s 0 in 0 2)))

  ;; A pipe port exercises the read-in method path (no data is copied
  ;; into the destination until the method succeeds).
  (let-values ([(in out) (make-pipe)])
    (write-bytes #"ZZ" out)
    (close-output-port out)
    (define b (immutable-b))
    (err/rt-test (read-bytes! b in 0 2) exn:fail:contract? #rx"immutable")
    (test #"abcd" b)
    (test #"ZZ" (read-bytes 2 in)))

  (let-values ([(in out) (make-pipe)])
    (write-bytes #"ZZ" out)
    (close-output-port out)
    (define b (immutable-b))
    (err/rt-test (peek-bytes! b 0 in 0 2) exn:fail:contract? #rx"immutable")
    (test #"abcd" b)
    (test #"ZZ" (read-bytes 2 in)))

  ;; The rejection must happen before the port is consulted: a closed
  ;; port must still report the buffer-contract violation, not a
  ;; closed-port error (the closed check is the first thing the
  ;; internal reader does).
  (let ([b (immutable-b)] [in (open-input-bytes #"ZZ")])
    (close-input-port in)
    (err/rt-test (read-bytes! b in 0 2) exn:fail:contract? #rx"immutable")
    (test #"abcd" b))
  (let ([s (immutable-s)] [in (open-input-string "ZZ")])
    (close-input-port in)
    (err/rt-test (read-string! s in 0 2) exn:fail:contract? #rx"immutable")
    (test "abcd" s))

  ;; Regression guard: mutable destinations still receive input.
  (let ([b (make-bytes 4 97)] [in (open-input-bytes #"ZZ")])
    (test 2 (read-bytes! b in 0 2))
    (test #"ZZaa" b))
  (let ([b (make-bytes 4 97)] [in (open-input-bytes #"ZZ")])
    (test 2 (read-bytes-avail! b in 0 2))
    (test #"ZZaa" b))
  (let ([b (make-bytes 4 97)] [in (open-input-bytes #"ZZ")])
    (test 2 (peek-bytes! b 0 in 0 2))
    (test #"ZZaa" b)
    (test #"ZZ" (read-bytes 2 in)))
  (let ([b (make-bytes 4 97)] [in (open-input-bytes #"ZZ")])
    (test 2 (peek-bytes-avail! b 0 #f in 0 2))
    (test #"ZZaa" b))
  (let ([s (make-string 4 #\a)] [in (open-input-string "ZZ")])
    (test 2 (read-string! s in 0 2))
    (test "ZZaa" s))
  (let ([s (make-string 4 #\a)] [in (open-input-string "ZZ")])
    (test 2 (peek-string! s 0 in 0 2))
    (test "ZZaa" s)
    (test "ZZ" (read-string 2 in))))

;; ----------------------------------------
;; a pipe limit too large for a C `int`

(let-values ([(i o) (make-pipe (expt 2 31))])
  (write-bytes #"abc" o)
  (test #"abc" read-bytes 3 i))

(report-errs)
