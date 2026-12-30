#lang racket/base
(require openssl
         openssl/private/add-cert
         racket/runtime-path
         rackunit)

;; Tests that a certificate source that is skipped because of `#:try? #t`
;; does not disturb a connection that is already open. A failed load leaves
;; an entry in OpenSSL's error queue, and `SSL_get_error` consults the queue.

(define-runtime-path server-key "server_key.pem")
(define-runtime-path server-crt "server_crt.pem")

(define (check-echo-after disturb!)
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (define server-ctx
      (ssl-make-server-context #:private-key `(pem ,server-key)
                               #:certificate-chain server-crt))
    (define listener (ssl-listen 0 5 #t "127.0.0.1" server-ctx))
    (define-values (host port peer-host peer-port) (ssl-addresses listener #t))
    (thread
     (lambda ()
       (define-values (in out) (ssl-accept listener))
       (let loop ()
         (define line (read-line in))
         (unless (eof-object? line)
           (write-string line out)
           (newline out)
           (flush-output out)
           (loop)))))
    (define-values (in out) (ssl-connect "127.0.0.1" port))
    (define (echo str)
      (write-string str out)
      (newline out)
      (flush-output out)
      (read-line in))
    (check-equal? (echo "before") "before")
    (disturb!)
    (check-equal? (echo "after") "after"))
  (custodian-shutdown-all cust))

(when ssl-available?
  (test-case "skipping a missing certificate file"
    (check-echo-after
     (lambda ()
       (ssl-load-verify-source! (ssl-make-client-context)
                                (build-path (find-system-path 'temp-dir) "no-such-cert.pem")
                                #:try? #t))))

  (test-case "skipping an invalid certificate"
    (check-echo-after
     (lambda ()
       (check-false (d2i_X509 #"not a certificate"))))))
