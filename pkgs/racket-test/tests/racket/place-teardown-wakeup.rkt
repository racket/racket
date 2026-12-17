#lang racket/base
;; A place's rktio must not be woken after the place has terminated:
;; `place-break` on a place that is already done, and a future that is
;; still running when its place is killed or broken.
(require racket/place racket/future)

(define (busy-place)
  (place ch
    (future (lambda () (let loop ([i 0]) (if (< i 1000000) (loop (add1 i)) 'done))))
    (with-handlers ([exn:break? void])
      (place-channel-put ch 'up)
      (let loop () (place-channel-get ch) (loop)))))

(define (run-all)
  ;; break a place that has already terminated
  (define p (place ch (place-channel-get ch)))
  (place-kill p)
  (sleep 0.1) ; let the place finish tearing down
  (place-break p)
  (place-break p 'terminate)
  ;; racy: tear down a place while its future is still running
  (for* ([kill! (in-list (list place-kill place-break))]
         [i (in-range 20)])
    (define p (busy-place))
    (place-channel-get p)
    (sleep 0.01)
    (kill! p)
    (place-wait p))
  (printf "place-teardown-wakeup: ok\n"))

(module+ main (run-all))
(module+ test (run-all))
