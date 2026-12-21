#lang racket/base

;; The wire over the simulated entity: the full TCP story — connect
;; with routing activation, a diagnostic round trip, alive-check
;; answering mid-stream, wrong-target NACK, the reset-drop reconnect
;; policy — plus UDP discovery and the receive timeout.

(module+ test
  (require (only-in diag/uds/protocol uds-response)
           racket/list
           rackunit
           "channel.rkt"
           "frame.rkt"
           "sim.rkt"
           "wire.rkt")

  ;; Direct frame write through the client's output port (the NACK
  ;; test needs a frame the client's own send face would not build).
  (define (write-raw! c frame)
    (define out (unbox (doip-client-out-box c)))
    (display (list->bytes (doip-frame->bytes frame)) out)
    (flush-output out))

  (define (echo-handler request)
    ;; Answers the request with its SID +0x40 echo (a one-line UDS
    ;; stand-in: the handler contract, not the stack, is under test).
    (if (and (pair? request) (= (car request) #x11))
        (cons (cons #x51 (cdr request)) 0)
        (cons (cons (bitwise-ior #x40 (car request)) (cdr request)) 0)))

  (test-case "connect, routing activation, diagnostic round trip"
    (define server (start-simulated-doip-server #:handler echo-handler))
    (define port (simulated-doip-server-listen-port server))
    (define c (make-doip-client #x0E00 #x0E10))
    (doip-client-connect! c "127.0.0.1" port)
    (check-true (doip-client-connected? c))
    (doip-client-send-request! c '(#x22 #xF1 #x90))
    (check-equal? (doip-client-receive-response! c) '(#x62 #xF1 #x90))
    (doip-client-disconnect! c)
    (check-false (doip-client-connected? c))
    (simulated-doip-server-dispose! server))

  (test-case "the channel reconnects after a reset drops the link"
    (define server
      (start-simulated-doip-server #:handler echo-handler
                                   #:close-on-reset? #t
                                   #:refuse-seconds 1
                                   #:enable-discovery #f))
    (define port (simulated-doip-server-listen-port server))
    (define ch
      (make-doip-channel "127.0.0.1" port #x0E00 #x0E10
                         #:reconnect-attempts 6
                         #:reconnect-delay-ms 250))
    ;; The pre-reset exchange works.
    (check-equal? (doip-channel-request ch '(#x22 #xF1 #x90))
                  (uds-response #t #x22 '(#xF1 #x90) #f))
    ;; The reset ANSWERS (0x51) and then takes the link down; the next
    ;; request reconnects within the refuse window through a fresh
    ;; link.
    (check-equal? (doip-channel-request ch '(#x11 #x01))
                  (uds-response #t #x11 '(#x01) #f))
    (check-equal? (doip-channel-request ch '(#x22 #xF1 #x90))
                  (uds-response #t #x22 '(#xF1 #x90) #f))
    (check-true (>= (doip-channel-reconnect-count ch) 1))
    (simulated-doip-server-dispose! server))

  (test-case "exhausted reconnect surfaces the transport error"
    (define server
      (start-simulated-doip-server #:handler echo-handler
                                   #:close-on-reset? #t
                                   #:refuse-seconds 60
                                   #:enable-discovery #f))
    (define port (simulated-doip-server-listen-port server))
    (define ch
      (make-doip-channel "127.0.0.1" port #x0E00 #x0E10
                         #:reconnect-attempts 1
                         #:reconnect-delay-ms 100))
    (doip-channel-request ch '(#x22 #xF1 #x90))
    ;; The reset answers and drops the link; the follow-up read has no
    ;; live ECU to reach and the reconnect budget is 1.
    (doip-channel-request ch '(#x11 #x01))
    (check-exn doip-connection-error?
               (lambda () (doip-channel-request ch '(#x22 #xF1 #x90))))
    (check-true (>= (doip-channel-reconnect-count ch) 1))
    (simulated-doip-server-dispose! server))

  (test-case "a silent handler makes the receive time out honestly"
    (define server
      (start-simulated-doip-server
       #:handler (lambda (_req) #f)
       #:enable-discovery #f))
    (define port (simulated-doip-server-listen-port server))
    (define c (make-doip-client #x0E00 #x0E10))
    (doip-client-connect! c "127.0.0.1" port)
    (doip-client-send-request! c '(#x22 #xF1 #x90))
    (define started (current-inexact-milliseconds))
    (check-exn exn:fail:doip?
               (lambda ()
                 (doip-client-receive-response! c #:timeout-ms 400)))
    (check-true (< (- (current-inexact-milliseconds) started) 3000))
    (doip-client-disconnect! c)
    (simulated-doip-server-dispose! server))

  (test-case "UDP discovery finds the simulated entity"
    (define server
      (start-simulated-doip-server #:handler echo-handler))
    (define identities (doip-client-discover 700))
    (check-true (and (pair? identities) #t))
    (define found (findf (lambda (i)
                           (string=? (doip-vehicle-identity-vin i)
                                     "FAMDOIPSIM000001"))
                         identities))
    (check-true (and found #t))
    (check-equal? (doip-vehicle-identity-logical-address found) #x0E10)
    (simulated-doip-server-dispose! server))

  (test-case "a wrong target answers a negative acknowledgement"
    (define server
      (start-simulated-doip-server #:handler echo-handler
                                   #:enable-discovery #f))
    (define port (simulated-doip-server-listen-port server))
    (define c (make-doip-client #x0E00 #x0E10))
    (doip-client-connect! c "127.0.0.1" port)
    ;; Speak straight to a target the entity does not own.
    (write-raw! c (make-doip-frame-diagnostic-message #x0E00 #x0E99 '(#x22)))
    (check-exn exn:fail:doip?
               (lambda () (doip-client-receive-response! c)))
    (doip-client-disconnect! c)
    (simulated-doip-server-dispose! server)))
