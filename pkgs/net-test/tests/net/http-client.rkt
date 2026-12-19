#lang racket/base
(module+ test
  (require file/gzip
           (for-syntax racket/base)
           (prefix-in hc: net/http-client)
           (prefix-in u: net/url)
           racket/list
           racket/match
           racket/port
           racket/promise
           racket/runtime-path
           racket/system
           racket/tcp
           rackunit)

  (define-runtime-path rst-server.rkt
    "http-client/rst-server.rkt")

  (define-syntax regexp-replace**
    (syntax-rules ()
      [(_ () s)
       s]
      [(_ ([from to] . more) s)
       (regexp-replace* from (regexp-replace** more s) to)]))

  (define (read-request in)
    ;; Simulate HTTP request reading enough to get the right number
    ;; of bytes.
    (define ob (open-output-bytes))
    (regexp-match #rx"\r\n\r\n" in 0 #f ob)
    (write-bytes #"\r\n\r\n" ob)
    (define bstr (get-output-bytes ob))
    (cond
     [(regexp-match #rx"Content-Length: ([0-9]+)" bstr)
      => (lambda (m)
           (bytes-append bstr (read-bytes
                               (string->number (bytes->string/utf-8 (cadr m)))
                               in)))]
     [(regexp-match? #rx"^PUT" bstr)
      (bytes-append bstr (read-request in))]
     [else bstr]))

  (define-syntax (tests stx)
    (syntax-case stx ()
      [(_ t ...)
       (with-syntax
           ([(t.test ...)
             (for/list ([t (in-list (syntax->list #'(t ...)))])
               (quasisyntax/loc t
                 (test . #,t)))])
         (syntax/loc stx
           (begin t.test ...)))]))

  (define-syntax (test-e stx)
    (syntax-case stx ()
      [(_ the-port repeats init-e proc-e raw ereq estatus eheaders econtent)
       (quasisyntax/loc stx
         (let ([v init-e])
           (for ([i repeats])
             (define l (tcp-listen 0 40 #t "127.0.0.1"))
             (define-values (_1 the-port _2 _3)
               (tcp-addresses l #t))
             (define req #f)
             (define lt
               (thread
                (λ ()
                  (define-values (in out) (tcp-accept l))
                  (tcp-close l)
                  (set! req (read-request in))
                  (display raw out)
                  (flush-output out)
                  (close-output-port out)
                  (close-input-port in))))
             (define-values (status headers content-port)
               (proc-e v))
             #,(syntax/loc stx
                 (check-equal? status estatus))
             #,(syntax/loc stx
                 (check-equal? headers eheaders))
             #,(syntax/loc stx
                 (check-equal? (port->bytes content-port) econtent))
             (thread-wait lt)
             #,(syntax/loc stx
                 (check-equal?
                  (regexp-replace** ([(number->string the-port) "REDACTED"]
                                     [(regexp-quote (version)) "REDACTED"])
                                    req)
                  ereq)))))]))

  (define-syntax (test stx)
    (syntax-case stx ()
      [(_ method body raw ereq estatus eheaders econtent extra ...)
       (quasisyntax/loc stx
         (begin
           #,(syntax/loc stx
               (test-e the-port
                       1 #f
                       (lambda (ignored)
                         (hc:http-sendrecv "localhost" "/"
                                           #:ssl? #f
                                           #:port the-port
                                           #:method method
                                           #:headers empty
                                           #:data body
                                           extra ...))
                       raw ereq estatus eheaders econtent))
           #,(syntax/loc stx
               (test-e the-port
                       1 #f
                       (lambda (ignored)
                         (let ([c (hc:http-conn-open "localhost"
                                                     #:port the-port
                                                     #:ssl? #f)])
                           (check-equal? #t (hc:http-conn-live? c))
                           (check-equal? #t (hc:http-conn-liveable? c))
                           (hc:http-conn-send! c
                                               "/"
                                               #:method method
                                               #:headers empty
                                               #:close? #t
                                               #:data body
                                               extra ...)
                           (begin0
                            (hc:http-conn-recv! c
                                                #:method method
                                                #:close? #t)
                            (check-equal? #f (hc:http-conn-live? c))
                            (check-equal? #f (hc:http-conn-liveable? c)))))
                       raw ereq estatus eheaders econtent))
           #,(syntax/loc stx
               (test-e the-port
                       3 (hc:http-conn)
                       (lambda (c)
                         (check-equal? #f (hc:http-conn-live? c))
                         (check-equal? #f (hc:http-conn-liveable? c))
                         (hc:http-conn-open! c "localhost"
                                             #:port the-port
                                             #:ssl? #f)
                         (check-equal? #t (hc:http-conn-live? c))
                         (check-equal? #t (hc:http-conn-liveable? c))
                         (hc:http-conn-send! c
                                             "/"
                                             #:method method
                                             #:headers empty
                                             #:close? #t
                                             #:data body
                                             extra ...)
                         (begin0
                          (hc:http-conn-recv! c
                                              #:method method
                                              #:close? #t)
                          (check-equal? #f (hc:http-conn-live? c))
                          (check-equal? #f (hc:http-conn-liveable? c))))
                       raw ereq estatus eheaders econtent))
           #,(syntax/loc stx
               (test-e the-port
                       1 #f
                       (lambda (ignored)
                         (u:http-sendrecv/url
                          (u:make-url "http" #f "localhost" the-port #t
                                      (list (u:path/param "" empty)) empty #f)
                          #:method method
                          #:headers empty
                          #:data body
                          extra ...))
                       raw ereq estatus eheaders econtent))))]))

  (tests
   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"
    #:content-decode '(gzip)]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"
    #:content-decode '(deflate)]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"
    #:content-decode '()]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\nContent-Type: text/plain\n\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 62\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain" #"Content-Length: 62")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\ncontent-length: 62\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain" #"content-length: 62")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n20\r\nThis is the data in the first ch\r\n21\r\nand this is the second oneXXXXXXX\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chand this is the second oneXXXXXXX"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n20\r\nThis is the data in the first ch\r\n21\r\nand this is the second oneXXXXXXX\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chand this is the second oneXXXXXXX"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nThis is the data in the first chunk and this is the second one\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one\r\n"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n24\r\nThis is the data in the first chunk \r\n1A\r\nand this is the second one\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nThis is the data in the first chunk and this is the second one"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.0 200 OK"
    '(#"Content-Type: text/plain")
    #"This is the data in the first chunk and this is the second one"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\n\r\n20\r\nThis is the data in the first ch\r\n21\r\nand this is the second oneXXXXXXX\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked")
    #"This is the data in the first chand this is the second oneXXXXXXX"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\nAnother-Header: ta-daa\r\n\r\n20\r\nThis is the data in the first ch\r\n21\r\nand this is the second oneXXXXXXX\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked" #"Another-Header: ta-daa")
    #"This is the data in the first chand this is the second oneXXXXXXX"]

   ["GET" #f "HTTP/1.1 301 Moved Permanently\r\nLocation: http://localhost:9002/whatever\r\n\r\nstuff"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 301 Moved Permanently"
    '(#"Location: http://localhost:9002/whatever")
    #"stuff"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\nAnother-Header: ta-daa\r\n\r\n20\r\nThis is the data in the first ch\r\n21\r\nand this is the second oneXXXXXXX\r\n0\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked" #"Another-Header: ta-daa")
    #"This is the data in the first chand this is the second oneXXXXXXX"]

   ["GET" #f "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\nAnother-Header: ta-daa\r\n\r\nbb \r\n<HTML>\n\t\t\t\t\t  <HEAD>\n\t\t\t\t\t  <TITLE>ABCNANOTECH Co., LTD.</TITLE>\n\t\t\t\t\t  </HEAD>\n\t\t\t\t\t  <FRAMESET ROWS=\"100%,*\" border=0>\n\t\t\t\t\t  <FRAME src=http://nanotech.co.kr></FRAMESET>\n\t\t\t\t\t  </HTML>\r\n0\r\n\r\n"
    #"GET / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '(#"Content-Type: text/plain" #"Transfer-Encoding: chunked" #"Another-Header: ta-daa")
    #"<HTML>\n\t\t\t\t\t  <HEAD>\n\t\t\t\t\t  <TITLE>ABCNANOTECH Co., LTD.</TITLE>\n\t\t\t\t\t  </HEAD>\n\t\t\t\t\t  <FRAMESET ROWS=\"100%,*\" border=0>\n\t\t\t\t\t  <FRAME src=http://nanotech.co.kr></FRAMESET>\n\t\t\t\t\t  </HTML>"]

   ["PUT" #f "HTTP/1.1 200 OK\r\n\r\n"
    #"PUT / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '()
    #""]

   ["PUT" #"frob" "HTTP/1.1 200 OK\r\n\r\n"
    #"PUT / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nContent-Length: 4\r\nConnection: close\r\n\r\nfrob"
    #"HTTP/1.1 200 OK"
    '()
    #""]

   ["PUT" "frob" "HTTP/1.1 200 OK\r\n\r\n"
    #"PUT / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nContent-Length: 4\r\nConnection: close\r\n\r\nfrob"
    #"HTTP/1.1 200 OK"
    '()
    #""]

   ["PUT"
    (λ (w) (w "fr") (w "ob"))
    "HTTP/1.1 200 OK\r\n\r\n"
    #"PUT / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n2\r\nfr\r\n2\r\nob\r\n0\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '()
    #""]

   ["PUT"
    (λ (w) (void))
    "HTTP/1.1 200 OK\r\n\r\n"
    #"PUT / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n0\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '()
    #""]

   ["HEAD" #f "HTTP/1.1 200 OK\r\n\r\n"
    #"HEAD / HTTP/1.1\r\nHost: localhost:REDACTED\r\nUser-Agent: Racket/REDACTED (net/http-client)\r\nAccept-Encoding: gzip,deflate\r\nConnection: close\r\n\r\n"
    #"HTTP/1.1 200 OK"
    '()
    #""])

  ;; Body-less keep alive tests.
  ;; https://datatracker.ietf.org/doc/html/rfc2616#section-10.1
  ;; https://datatracker.ietf.org/doc/html/rfc2616#section-10.2.5
  ;; https://datatracker.ietf.org/doc/html/rfc2616#section-10.3.5
  (let ()
    (define l (tcp-listen 0 128 #t "127.0.0.1"))
    (define-values (_host1 port _host2 _port2)
      (tcp-addresses l #t))
    (with-handlers ([exn:fail? (lambda (e)
                                 (tcp-close l)
                                 (raise e))])
      (thread
       (lambda ()
         (define-values (in out)
           (tcp-accept l))
         (for ([response '("HTTP/1.1 104 Not Real\r\nConnection: keep-alive\r\n"
                           "HTTP/1.1 204 No Content\r\nConnection: keep-alive\r\n"
                           "HTTP/1.1 304 Not Modified\r\nConnection: keep-alive\r\n")])
           (void (read-request in))
           (display response out)
           (fprintf out "\r\n")
           (flush-output out))
         (close-input-port in)
         (close-output-port out)))
      (define hc (hc:http-conn-open "127.0.0.1" #:port port))
      (void
       (sync
        (thread
         (lambda ()
           (for ([expected-status '(#"HTTP/1.1 104 Not Real"
                                    #"HTTP/1.1 204 No Content"
                                    #"HTTP/1.1 304 Not Modified")])
             (let-values ([(status _heads port) (hc:http-conn-sendrecv! hc "/")])
               (check-equal? status expected-status)
               (close-input-port port)))))
        (handle-evt
         (alarm-evt (+ (current-inexact-milliseconds) 5000))
         (lambda (_)
           (fail "timed out")))))))

  (test-case "reuse a connection after a chunked response"
    (for ([trailers (in-list '(#"" #"X-Trailer: value\r\n"))])
      (define responses
        (open-input-bytes
         (bytes-append #"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                       #"5\r\nhello\r\n0\r\n" trailers #"\r\n"
                       #"HTTP/1.1 201 Created\r\nContent-Length: 3\r\n\r\nyes")))
      (define c (hc:http-conn))
      (hc:http-conn-open! c "localhost"
                          #:ssl? (list #f responses (open-output-bytes) close-output-port))
      (define-values (status1 _headers1 body1) (hc:http-conn-sendrecv! c "/first"))
      (check-equal? status1 #"HTTP/1.1 200 OK")
      (check-equal? (port->bytes body1) #"hello")
      (check-true (hc:http-conn-live? c))
      (define-values (status2 _headers2 body2) (hc:http-conn-sendrecv! c "/second"))
      (check-equal? status2 #"HTTP/1.1 201 Created")
      (check-equal? (port->bytes body2) #"yes")
      (hc:http-conn-close! c)))

  (require (prefix-in es: "http-proxy/echo-server.rkt")
           (prefix-in ps: "http-proxy/proxy-server.rkt"))

  (define-values (es:port es:server-thread es:shutdown-server)
    (es:server))

  (define-values (ps:port ps:server-thread ps:shutdown-server)
    (ps:server))

  (check-equal?
    (let-values (([ssl-ctx from to abandon-p]
                  (hc:http-conn-CONNECT-tunnel "localhost" ps:port
                                               "localhost" es:port #:ssl? #f)))
      (fprintf to "MONKEYS\n")
      (abandon-p to)
      (begin0
        (read-line from)
        (abandon-p from)))
    "MONKEYS")

  ;; Test http-conn-CONNECT-tunnel with proxy authentication
  ;; This test creates a simple server that captures the request and verifies
  ;; that the Proxy-Authorization header is sent correctly
  (let ()
    (local-require (prefix-in gs: "http-proxy/generic-server.rkt")
                   net/base64)
    (define captured-request #f)
    (define-values (auth-proxy-port auth-proxy-thread auth-proxy-kill)
      (gs:serve
       (lambda (inp outp)
         ;; Read and capture the CONNECT request
         (set! captured-request
               (for/list ((l (in-lines inp 'return-linefeed))
                          #:break (string=? l ""))
                 l))
         ;; Send a 200 response to establish the tunnel
         (display "HTTP/1.1 200 Connection Established\r\n\r\n" outp)
         (flush-output outp)
         ;; Echo back whatever is sent through the tunnel
         (define line (read-line inp))
         (unless (eof-object? line)
           (displayln line outp)
           (flush-output outp)))))

    (define test-credentials "testuser:testpassword")
    (define expected-auth-header
      (format "Proxy-Authorization: Basic ~a"
              (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 test-credentials) #""))))

    (define-values (ssl-ctx from to abandon-p)
      (hc:http-conn-CONNECT-tunnel "localhost" auth-proxy-port
                                   "targethost" 443
                                   #:ssl? #f
                                   #:proxy-auth test-credentials))

    ;; Send something through the tunnel and read it back
    (fprintf to "TEST\n")
    (flush-output to)
    (define response (read-line from))
    (abandon-p to)
    (abandon-p from)
    (auth-proxy-kill)

    ;; Verify the CONNECT request included the Proxy-Authorization header
    (check-true (list? captured-request))
    (check-not-false (member expected-auth-header captured-request)
                     (format "Expected Proxy-Authorization header not found. Got: ~a" captured-request))
    (check-equal? response "TEST"))

  (let ([c (hc:http-conn)])
    (check-false (hc:http-conn-live? c))
    (check-false (hc:http-conn-liveable? c))

    (hc:http-conn-open! c "localhost"
                        #:port es:port
                        #:ssl? #f
                        #:auto-reconnect? #t)
    (check-true (hc:http-conn-live? c))
    (check-true (hc:http-conn-liveable? c))

    (let-values ([(status headers content-port)
                  (hc:http-conn-sendrecv! c
                                          "/"
                                          #:close? #t
                                          #:data #"BANANAS")])
      (check-false (hc:http-conn-live? c))
      (check-true (hc:http-conn-liveable? c))
      (check-equal? (port->bytes content-port) #"BANANAS"))

    (let-values ([(status headers content-port)
                  (hc:http-conn-sendrecv! c
                                          "/"
                                          #:close? #t
                                          #:data #"MONKEYS")])
      (check-false (hc:http-conn-live? c))
      (check-true (hc:http-conn-liveable? c))
      (check-equal? (port->bytes content-port) #"MONKEYS")))

  (ps:shutdown-server)
  (es:shutdown-server)

  ;; crf: https://github.com/racket/racket/issues/4503
  ;; net/http-client: http-conn-send! and http-conn-recv! use incorrect regexes to parse headers
  (let ()
    (local-require (prefix-in gs: "http-proxy/generic-server.rkt"))
    (define (test-colon-field-lws response-raw)
      (define-values (gs:port gs:thread gs:kill)
        (gs:serve
          (lambda (inp outp)
            (void (read-request inp))
            (display response-raw outp)
            (flush-output outp)
            ; returning will close outp and mask the hang
            (sync))))

      (define c (hc:http-conn-open "localhost" #:port gs:port #:ssl? #f))
      (check-true (hc:http-conn-live? c))
      (define-values (status-line _headers bodyp)
        (hc:http-conn-sendrecv! c "" #:method #"GET" #:headers empty #:close? #t))
      (check-equal? status-line #"HTTP/1.1 200 OK")
      (sync
        (thread (lambda () (check-equal? (port->bytes bodyp) #"MONKEYS")))
        (handle-evt
         (alarm-evt (+ (current-inexact-monotonic-milliseconds) 2000) #t)
         (lambda (_) (fail "timed out"))))
      (void))

    (define cases (list #"HTTP/1.1 200 OK\r\nContent-Length:7\r\n\r\nMONKEYS"
                        #"HTTP/1.1 200 OK\r\nContent-Length:\t\t7\r\n\r\nMONKEYS"
                        #"HTTP/1.1 200 OK\r\nContent-Length:\t   \t        7\r\n\r\nMONKEYS"))

    (for ([raw (in-list cases)])
      (with-check-info (['response-raw raw])
        (test-colon-field-lws raw))))

  ;; A Content-Length is 1*DIGIT and a chunk-size is 1*HEXDIG, so a value
  ;; that only `string->number` accepts must not frame the response.
  (let ()
    (local-require (prefix-in gs: "http-proxy/generic-server.rkt"))

    ;; Answers one request with `raw`, then closes, and reports either
    ;; (list <status> <body> <still live?>) or (list 'error <message>).
    (define (framing-result raw)
      (define-values (gs:port _gs:thread gs:kill)
        (gs:serve
         (lambda (inp outp)
           (void (read-request inp))
           (write-bytes raw outp)
           (flush-output outp))))
      (define c (hc:http-conn-open "localhost" #:port gs:port #:ssl? #f))
      (define result (make-channel))
      (define reader
        (thread
         (lambda ()
           (channel-put
            result
            (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
              (define-values (status _headers bodyp)
                (hc:http-conn-sendrecv! c "/"))
              (list status (port->bytes bodyp) (hc:http-conn-live? c)))))))
      (begin0
        (or (sync/timeout 10 result)
            (begin (kill-thread reader) 'timed-out))
        (gs:kill)))

    ;; When "-1" ends the first response, the second one is left in the
    ;; connection and is read as the reply to the next request sent on it.
    (check-equal?
     (framing-result #"HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nPWNED")
     (list #"HTTP/1.1 200 OK"
           #"HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nPWNED"
           #f))

    (for ([cl (in-list '(#"+4" #"#x4" #"1e0" #"4/1"))])
      (with-check-info (['content-length cl])
        (check-equal?
         (framing-result (bytes-append #"HTTP/1.1 200 OK\r\nContent-Length: " cl
                                       #"\r\n\r\nbodymore"))
         (list #"HTTP/1.1 200 OK" #"bodymore" #f))))

    (for ([size (in-list '(#"+5" #"#x5" #"5/1"))])
      (with-check-info (['chunk-size size])
        (match (framing-result (bytes-append #"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
                                             size #"\r\nhello\r\n0\r\n\r\n"))
          [(list 'error msg)
           (check-regexp-match #rx"Could not parse" msg)]
          [other
           (fail (format "expected a parse error, got ~e" other))])))

    ;; Framing that HTTP does define keeps working.
    (check-equal?
     (framing-result #"HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nbody")
     (list #"HTTP/1.1 200 OK" #"body" #t))

    ;; A connection that closes before Content-Length bytes arrive
    ;; truncates the body, which must not read as a complete one.
    (match (framing-result #"HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nbody")
      [(list 'error msg)
       (check-regexp-match #rx"connection closed before the end of the response body" msg)
       (check-regexp-match #rx"received bytes: 4" msg)]
      [other
       (fail (format "expected a truncation error, got ~e" other))])
    (check-equal?
     (framing-result #"HTTP/1.1 200 OK\r\nConnection: close\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n")
     (list #"HTTP/1.1 200 OK" #"hello" #f))

    (match (framing-result #"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\nX-Trailer: value\r\n")
      [(list 'error msg)
       (check-regexp-match #rx"Connection ended early" msg)]
      [other
       (fail (format "expected a truncation error, got ~e" other))]))

  ;; A CR or LF in the method, uri, or a header must not be able to
  ;; inject headers or a second request; nothing should be sent.
  (let ()
    (define l (tcp-listen 0 40 #t "127.0.0.1"))
    (define-values (_host1 port _host2 _port2)
      (tcp-addresses l #t))
    (define received #f)
    (define lt
      (thread
       (lambda ()
         (define-values (in out) (tcp-accept l))
         (tcp-close l)
         (set! received (port->bytes in))
         (close-output-port out))))
    (define hc (hc:http-conn-open "127.0.0.1" #:port port))
    (check-exn
     #rx"uri contains a carriage return or linefeed"
     (lambda ()
       (hc:http-conn-send! hc "/a\r\nX-Injected: 1")))
    (check-exn
     #rx"method contains a carriage return or linefeed"
     (lambda ()
       (hc:http-conn-send! hc "/" #:method "GET /a HTTP/1.1\r\nX-Injected: 1\r\nX:")))
    (check-exn
     #rx"header contains a carriage return or linefeed"
     (lambda ()
       (hc:http-conn-send! hc "/" #:headers '(#"X-A: 1\nX-Injected: 1"))))
    (hc:http-conn-close! hc)
    (thread-wait lt)
    (check-equal? received #""))

  ;; Ensure decoding errors are raised in the http-conn-recv!ing thread.
  ;; xref: https://github.com/Bogdanp/racket-http-easy/issues/35
  (let ()
    (for ([coding (in-list '(deflate gzip))]
          [exn-re (in-list '(#rx"inflate: error in compressed data"
                             #rx"gnu-unzip: bad header"))])
      (local-require (prefix-in gs: "http-proxy/generic-server.rkt"))
      (define-values (gs:port _gs:thread gs:kill)
        (gs:serve
         (lambda (in out)
           (void (read-request in))
           (fprintf out "HTTP/1.1 200 OK\r\n")
           (fprintf out "Content-Encoding: ~a\r\n" coding)
           (fprintf out "\r\n")
           (fprintf out "abc123")
           (flush-output out))))
      (define c (hc:http-conn-open "localhost" #:port gs:port))
      (check-exn
       exn-re
       (lambda ()
         (define-values (status _headers in)
           (hc:http-conn-sendrecv! c ""))
         (check-equal? status #"HTTP/1.1 200 OK")
         (read-line in)))
      (gs:kill)))

  (let ()
    (for ([coding (in-list '(deflate gzip))]
          [encode (in-list (list deflate (λ (in out) (gzip-through-ports in out #f 0))))])
      (local-require (prefix-in gs: "http-proxy/generic-server.rkt"))
      (define data
        (let ([out (open-output-bytes)])
          (encode (open-input-bytes (make-bytes 100 65)) out)
          (get-output-bytes out)))
      (define-values (gs:port _gs:thread gs:kill)
        (gs:serve
         (lambda (in out)
           (void (read-request in))
           (fprintf out "HTTP/1.1 200 OK\r\n")
           (fprintf out "Transfer-Encoding: chunked\r\n")
           (fprintf out "Content-Encoding: ~a\r\n" coding)
           (fprintf out "\r\n")
           (fprintf out "~x\r\n" (bytes-length data))
           (write-bytes data out)
           (fprintf out "\r\n")
           ;; terminating chunk intentionally left out
           (flush-output out)
           (sync never-evt))))
      (define c (hc:http-conn-open "localhost" #:port gs:port))
      (define-values (status _headers in)
        (hc:http-conn-sendrecv! c ""))
      (check-equal? status #"HTTP/1.1 200 OK")
      (define response-promise
        (delay/thread
         (copy-port in (open-output-nowhere))))
      (sync (system-idle-evt))
      (hc:http-conn-close! c)
      (check-exn
       #rx"input port is closed"
       (lambda ()
         (unless (sync/timeout 10 response-promise)
           (fail-check "timed out waiting for response"))
         (force response-promise)))
      (gs:kill)))

  ;; Test that a RST from a client during body transfer doesn't deadlock.
  (when (memq (system-type 'os) '(unix macosx))
    (for ([chunked? (in-list '(#f #t))])
      (match-define (list stdout stdin _pid stderr control)
        (parameterize ([current-subprocess-custodian-mode 'kill]
                       [subprocess-group-enabled #t])
          (define mode (if chunked? "chunked" "full"))
          (process* (find-system-path 'exec-file) rst-server.rkt mode)))
      (dynamic-wind
        void
        (lambda ()
          (define stderr-thd (thread (lambda () (copy-port stderr (current-error-port)))))
          (match-define (regexp #rx"PORT: (.+)" (list _ (app string->number port)))
            (read-line stdout))
          (define stdout-thd (thread (lambda () (copy-port stdout (current-output-port)))))
          (define c (hc:http-conn))
          (hc:http-conn-open! c "127.0.0.1" #:port port)
          (check-true (hc:http-conn-live? c))
          (define-values (_status _headers in)
            (hc:http-conn-sendrecv! c "/"))
          (check-exn
           #rx"Connection reset by peer"
           (lambda ()
             (println (read-line in))))
          ;; Ensure the port stays in an errored state.
          (check-exn
           #rx"Connection reset by peer"
           (lambda ()
             (println (read-line in))))
          (kill-thread stdout-thd)
          (kill-thread stderr-thd))
        (lambda ()
          (control 'interrupt)
          (control 'wait)
          (close-input-port stdout)
          (close-input-port stderr)
          (close-output-port stdin))))))
