#lang racket/base

;; The DoIP channel: connect + routing-activate once, then UDS over
;; diagnostic messages with a bounded reconnect policy. The flash
;; engine integration stays product-side (FlashPilot); what lives here
;; is the transport discipline: connection-class errors retry, UDS
;; failures pass through untouched.

(require diag/uds/protocol
         "frame.rkt"
         "wire.rkt")

(provide (struct-out doip-channel)
         make-doip-channel
         open-doip-channel!
         doip-channel-disconnect!
         doip-channel-transport
         doip-channel-connected?
         doip-channel-reconnect-count
         doip-channel-send!
         doip-channel-receive!
         doip-channel-uds-client
         doip-channel-request)

(struct doip-channel
  (host port tester-address ecu-address
        client-box mutex
        reconnect-attempts reconnect-delay-ms reconnect-count-box
        receive-timeout-ms)
  #:transparent)

;; reconnect-attempts 0 (the default) keeps the historical behavior: a
;; dropped link surfaces as an error. N > 0 retries the request on a
;; freshly re-established connection N times, sleeping reconnect-delay-ms
;; between rounds — the ECU must not be hammered mid-reboot.
(define (make-doip-channel host port tester-address ecu-address
                           #:reconnect-attempts [reconnect-attempts 0]
                           #:reconnect-delay-ms [reconnect-delay-ms 1000]
                           #:receive-timeout-ms [receive-timeout-ms 7000])
  (doip-channel host port tester-address ecu-address
                (box #f) (make-semaphore 1)
                reconnect-attempts reconnect-delay-ms (box 0)
                receive-timeout-ms))

(define (doip-channel-reconnect-count c)
  (unbox (doip-channel-reconnect-count-box c)))

(define (with-channel-mutex sema proc)
  (semaphore-wait/enable-break sema)
  (dynamic-wind void proc (lambda () (semaphore-post sema))))

(define (open-doip-channel! c)
  (with-channel-mutex
   (doip-channel-mutex c)
   (lambda ()
     (unless (unbox (doip-channel-client-box c))
       (define client (make-doip-client (doip-channel-tester-address c)
                                        (doip-channel-ecu-address c)))
       (doip-client-connect! client (doip-channel-host c)
                             (doip-channel-port c))
       (set-box! (doip-channel-client-box c) client)))))

;; Drops the current link and clears the client box so the next
;; open-doip-channel! performs a fresh TCP connect + routing activation.
(define (doip-channel-disconnect! c)
  (define client (unbox (doip-channel-client-box c)))
  (when client
    (doip-client-disconnect! client))
  (with-channel-mutex
   (doip-channel-mutex c)
   (lambda () (set-box! (doip-channel-client-box c) #f))))

(define (doip-channel-connected? c)
  (define client (unbox (doip-channel-client-box c)))
  (and client (doip-client-connected? client) #t))

;; Transport label for evidence/reports.
(define (doip-channel-transport c)
  (format "doip ~a:~a" (doip-channel-host c) (doip-channel-port c)))

;; Runs thunk with the channel's current client; on a connection-class
;; error, retries after a bounded disconnect / reconnect / routing
;; activation cycle. UDS-level failures pass straight through — the
;; recovery policy owns those, not the transport.
(define (with-doip-client c proc)
  (define attempts (doip-channel-reconnect-attempts c))
  (define delay-ms (doip-channel-reconnect-delay-ms c))
  (let loop ([round 0])
    (with-handlers
        ([exn:fail?
          (lambda (e)
            (cond
              [(and (< round attempts) (doip-connection-error? e))
               (set-box! (doip-channel-reconnect-count-box c)
                         (add1 (unbox (doip-channel-reconnect-count-box c))))
               (doip-channel-disconnect! c)
               (when (> delay-ms 0)
                 (sleep (/ delay-ms 1000.0)))
               (loop (add1 round))]
              [else (raise e)]))])
      (open-doip-channel! c)
      (proc (unbox (doip-channel-client-box c))))))

(define (doip-channel-send! c request)
  (with-doip-client
   c
   (lambda (client) (doip-client-send-request! client request))))

;; NOTE: a request's send may land in the kernel buffer of a dead link
;; (the error only surfaces on the receive). Request semantics here are
;; the diagnostic-read kind — the WHOLE round trip retries on a
;; connection-class error inside a fresh client; products with
;; non-idempotent requests drive the client faces directly.

(define (doip-channel-receive! c)
  (define client (unbox (doip-channel-client-box c)))
  (doip-client-receive-response!
   client #:timeout-ms (doip-channel-receive-timeout-ms c)))

;; The channel as a diag UDS client pair — products hand this to
;; uds-send/uds-require-positive unchanged.
(define (doip-channel-uds-client c)
  (make-uds-client
   (lambda (req cancel) (doip-channel-send! c req))
   (lambda (cancel poll) (doip-channel-receive! c))))

;; One UDS request through the channel: an exn:fail:uds answer (the
;; family's NRC carrier) and transport errors both raise to the caller;
;; the product wraps them at its boundary.
(define (doip-channel-request c request
                              #:timing [timing (uds-timing 1000 5000)])
  (with-doip-client
   c
   (lambda (client)
     (uds-send
      (make-uds-client
       (lambda (req cancel) (doip-client-send-request! client req))
       (lambda (cancel poll)
         (doip-client-receive-response!
          client #:timeout-ms (doip-channel-receive-timeout-ms c))))
      request
      #:timing timing))))
