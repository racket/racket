#lang racket/base
(require rackunit
         racket/file
         pkg/strip
         pkg/lib
         setup/getinfo
         net/url
         racket/tcp
         "util.rkt")

(this-test-is-run-by-the-main-test)

(pkg-tests

 (parameterize ([current-directory test-source-directory])
   (define tmp-dir (path->directory-path (make-temporary-file "tmp~a" 'directory)))
   (define pkg-path (build-path "test-pkgs" "pkg-strip"))
   (define pkg-dest-path (build-path tmp-dir "pkg-strip"))
   (define pkg-dest-path-for-built (build-path tmp-dir "pkg-strip-built"))
   (make-directory pkg-dest-path)
   (make-directory pkg-dest-path-for-built)

   (define rx:does-not-exist #rx"directory does not exist")

   ;; Giving path to nonexistent directory should raise a contract exception.
   (check-exn rx:does-not-exist (lambda () (check-strip-compatible 'source "pkg-strip" "does not exist" error)))

   (check-exn rx:does-not-exist (lambda () (check-strip-compatible 'binary "pkg-strip" "does not exist" error)))

   (check-exn rx:does-not-exist (lambda () (check-strip-compatible 'binary-lib "pkg-strip" "does not exist" error)))

   (check-exn rx:does-not-exist (lambda () (check-strip-compatible 'built "pkg-strip" "does not exist" error)))

   ;; Path to existing directory should succeed.
   (check-not-exn (lambda () (check-strip-compatible 'source "pkg-strip" pkg-path error)))

   ;; Giving path to nonexistent src directory should raise a contract exception.
   (check-exn exn:fail:contract? (lambda () (generate-stripped-directory 'source 5 pkg-dest-path)))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'binary "does not exist" pkg-dest-path)))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'binary-lib "does not exist" pkg-dest-path)))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'built "does not exist" pkg-dest-path)))

   ;; Giving path to nonexistent dest directory should raise a contract exception.
   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'source pkg-path "does not exist")))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'binary pkg-path "does not exist")))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'binary-lib pkg-path "does not exist")))

   (check-exn rx:does-not-exist (lambda () (generate-stripped-directory 'built pkg-path "does not exist")))

   ;; Paths to existing src and dest directories should succeed.
   (check-not-exn (lambda () (generate-stripped-directory 'source pkg-path pkg-dest-path)))

   ;; check that stripping from built to source correctly changes pkg type
   (check-equal?
    (begin
      (generate-stripped-directory 'source pkg-path pkg-dest-path-for-built)
      (generate-stripped-directory 'built pkg-dest-path-for-built pkg-dest-path-for-built)
      (generate-stripped-directory 'source pkg-dest-path-for-built pkg-dest-path-for-built)            
      ((get-info/full pkg-dest-path-for-built)
       'package-content-state
       (lambda () 'no-package-content-state)))
    'no-package-content-state)

   (check-equal? (call-in-pkg-timeout-sandbox (lambda () 10)) 10)
   (check-equal? (call-with-values (lambda () (call-in-pkg-timeout-sandbox (lambda () (values 1 2))))
                                   list)
                 (list 1 2))
   (check-exn #rx"something wrong"
              (lambda () (call-in-pkg-timeout-sandbox (lambda () (error "something wrong")))))
   (check-exn #rx"timeout"
              (lambda ()
                (parameterize ([current-pkg-network-timeout 1])
                  (call-in-pkg-timeout-sandbox (lambda () (sleep 100))))))
   (check-exn #rx"alt exn"
              (lambda ()
                (parameterize ([current-pkg-network-timeout 1])
                  (call-in-pkg-timeout-sandbox (lambda () (sleep 100))
                                               #:make-exn (lambda (msg cm) (exn:fail "alt exn" cm))))))

   ;; A request that times out is retried, so a catalog server that
   ;; accepts a connection and never answers it doesn't make a lookup fail
   (let ()
     (define listener (tcp-listen 0 5 #t "127.0.0.1"))
     (define-values (host port peer-host peer-port) (tcp-addresses listener #t))
     (define stalled #f)
     (define server
       (thread
        (lambda ()
          (define-values (i o) (tcp-accept listener))
          (set! stalled (cons i o)) ; keep the first connection open
          (let loop ()
            (define-values (i o) (tcp-accept listener))
            (let skip ()
              (define l (read-line i 'return-linefeed))
              (unless (or (eof-object? l) (equal? l ""))
                (skip)))
            (write-string "HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n(\"pkg-a\")" o)
            (close-output-port o)
            (close-input-port i)
            (loop)))))
     (check-equal? (parameterize ([current-pkg-catalogs
                                   (list (string->url (format "http://127.0.0.1:~a" port)))]
                                  [current-pkg-network-timeout 1])
                     (get-all-pkg-names-from-catalogs))
                   '("pkg-a"))
     (kill-thread server)
     (tcp-close listener))

   ))
