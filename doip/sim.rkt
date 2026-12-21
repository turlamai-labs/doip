#lang racket/base

;; The simulated DoIP entity: answers UDP discovery, accepts one
;; routing activation per connection, serves diagnostics through an
;; INJECTED handler — the wire untangled from FlashPilot's UDS
;; processor (products adapt their processor to the handler contract;
;; the transport test story needs no diagnostic stack of its own).
;;
;; Handler contract: (request-bytes -> (cons response-bytes delay-ms)
;; or #f). #f or an empty response stays silent (the tester times out
;; honestly); delay-ms paces the answer (responsePending modelling).
;; A #:close-on-reset? entity takes its TCP link down on SID 0x11 and
;; refuses connections for #:refuse-seconds — the model of an ECU
;; rebooting into a boot loader that verifies images.

(require racket/list
         racket/tcp
         racket/udp
         (only-in diag/support now-millis)
         "frame.rkt")

(provide (struct-out simulated-doip-server)
         start-simulated-doip-server
         simulated-doip-server-listen-port
         simulated-doip-server-dispose!)

(struct simulated-doip-server
  (listener tcp-thread udp-thread udp-sock port-box) #:transparent)

(define (start-simulated-doip-server
         #:handler handler
         #:tester-address [tester-address #x0E00]
         #:ecu-address [ecu-address #x0E10]
         #:vin [vin "FAMDOIPSIM000001"]
         #:enable-discovery [enable-discovery #t]
         #:close-on-reset? [close-on-reset? #f]
         #:refuse-seconds [refuse-seconds 0])
  ;; racket/tcp has no ephemeral-port query; probe a small range.
  (define-values (listener port*)
    (let probe ([attempt 0])
      (define candidate (+ 43400 (random 2000)))
      (with-handlers ([exn:fail:network? (lambda (_) (probe (add1 attempt)))])
        (values (tcp-listen candidate 16 #t) candidate))))
  (define udp-sock
    (and enable-discovery
         (let ([s (udp-open-socket)])
           (with-handlers ([exn:fail:network?
                            (lambda (_) (udp-close s) #f)])
             (udp-bind! s "127.0.0.1" doip-port)
             s))))
  ;; Timestamp until which new connections are dropped immediately
  ;; after accept.
  (define refuse-until-box (box 0))

  (define (serve-client in out)
    (when (> (unbox refuse-until-box) (now-millis))
      (sleep 0.02)
      (close-input-port in)
      (close-output-port out)
      (error 'sim-doip "refusing connections"))
    (define reader (make-sim-reader in))
    ;; Routing activation: exactly one per connection (single tester).
    (define activation (reader))
    (unless (= (doip-frame-type activation) pt-routing-activation-request)
      (sim-write! out (doip-frame pt-generic-header-nack '(#x02)))
      (error 'sim-doip "bad activation"))
    (define source (payload-u16 activation 0))
    (sim-write!
     out
     (doip-frame pt-routing-activation-response
                 (append (u16-be ecu-address) (u16-be source)
                         (list routing-accepted 0 0 0 0))))
    (let loop ()
      (with-handlers ([exn:fail? (lambda (_) (void))])
        (define frame (reader))
        (cond
          [(and (= (doip-frame-type frame) pt-diagnostic-message)
                (>= (length (doip-frame-payload frame)) 4))
           (define target (payload-u16 frame 2))
           (if (not (= target ecu-address))
               (begin
                 (sim-write!
                  out
                  (doip-frame pt-diagnostic-negative-acknowledgement
                              (append (u16-be target) (u16-be source)
                                      '(#x02))))
                 (loop))
               (let* ([request (doip-diagnostic-user-data frame)]
                      [result (handler request)])
                 (when (and (pair? result) (not (null? (car result))))
                   (when (> (cdr result) 0)
                     (sleep (/ (cdr result) 1000.0)))
                   (sim-write!
                    out
                    (make-doip-frame-diagnostic-message
                     ecu-address source (car result))))
                 ;; A resetting ECU takes its TCP link down with it and
                 ;; is unreachable while its boot loader verifies images.
                 (when (and close-on-reset?
                            (not (null? request))
                            (= (car request) #x11))
                   (set-box! refuse-until-box
                             (+ (now-millis)
                                (* 1000 (max 0 refuse-seconds))))
                   (sleep 0.05)
                   (close-input-port in)
                   (close-output-port out)
                   (error 'sim-doip "link closed on reset"))
                 (loop)))]
          [(= (doip-frame-type frame) pt-alive-check-request)
           (sim-write! out (doip-frame pt-alive-check-response
                                       '(#x00 #x00)))
           (loop)]
          [else (loop)]))))

  ;; Local copies of the wire primitives (the client-side reader has
  ;; product-facing timeout semantics; the simulator owns its loop).
  (define (payload-u16 frame offset)
    (let ([p (doip-frame-payload frame)])
      (+ (* 256 (list-ref p offset)) (list-ref p (add1 offset)))))

  (define (u16-be v)
    (list (bitwise-and (arithmetic-shift v -8) #xFF)
          (bitwise-and v #xFF)))

  (define (sim-read-chunk! in)
    (define buffer (make-bytes 1024))
    (define n (read-bytes-avail! buffer in))
    (if (and n (not (eof-object? n)) (> n 0))
        (bytes->list (subbytes buffer 0 n))
        (error 'sim-doip "peer closed")))

  (define (make-sim-reader in)
    (define buffer-box (box '()))
    (lambda ()
      (let loop ()
        (define input (unbox buffer-box))
        (define decoded (doip-try-decode input))
        (cond
          [decoded
           (define rest (list-tail input (cdr decoded)))
           (set-box! buffer-box rest)
           (car decoded)]
          [(> (length input) (* 16 1024))
           (error 'sim-doip "receive buffer exhausted")]
          [else
           (set-box! buffer-box (append input (sim-read-chunk! in)))
           (loop)]))))

  (define (sim-write! out frame)
    (display (list->bytes (doip-frame->bytes frame)) out)
    (flush-output out))

  (define tcp-thread*
    (thread
     (lambda ()
       (let loop ()
         (with-handlers ([exn:fail? (lambda (_) (void))])
           (define-values (in out) (tcp-accept listener))
           (thread
            (lambda ()
              (with-handlers ([exn:fail? (lambda (_) (void))])
                (serve-client in out)
                (close-input-port in)
                (close-output-port out))))
           (loop))))))
  (define udp-thread*
    (and udp-sock
         (thread
          (lambda ()
            (define buffer (make-bytes 2048))
            (define (udp-receive-bounded sock buf seconds)
              (define result-box (box #f))
              (define done (make-semaphore))
              (define worker
                (thread
                 (lambda ()
                   (with-handlers ([exn:fail? (lambda (_) (void))])
                     (define-values (len hostname port*)
                       (udp-receive! sock buf))
                     (set-box! result-box (list len hostname port*))
                     (semaphore-post done)))))
              (sync/timeout seconds done)
              (kill-thread worker)
              (unbox result-box))
            (let loop ()
              (define received
                (udp-receive-bounded udp-sock buffer 3600))
              (when received
                (let ([len (first received)]
                      [hostname (second received)]
                      [port*2 (third received)])
                  (when (and len (> len 0))
                    (define decoded
                      (with-handlers ([exn:fail:doip? (lambda (_) #f)])
                        (doip-try-decode
                         (bytes->list (subbytes buffer 0 len)))))
                    (when (and decoded
                               (= (doip-frame-type (car decoded))
                                  pt-vehicle-identification-request))
                      (define payload
                        (append
                         (take (append
                                (bytes->list (string->bytes/latin-1 vin))
                                (make-list 17 0))
                               17)
                         (u16-be ecu-address)
                         (make-list 13 0)))
                      (with-handlers ([exn:fail:network? (lambda (_) (void))])
                        (udp-send-to
                         udp-sock hostname port*2
                         (list->bytes
                          (doip-frame->bytes
                           (doip-frame
                            pt-vehicle-identification-response payload)))))))
                (loop))))))))
  (simulated-doip-server listener tcp-thread* udp-thread* udp-sock
                         (box port*)))

(define (simulated-doip-server-listen-port server)
  (unbox (simulated-doip-server-port-box server)))

(define (simulated-doip-server-dispose! server)
  (tcp-close (simulated-doip-server-listener server))
  (when (simulated-doip-server-udp-sock server)
    (udp-close (simulated-doip-server-udp-sock server)))
  (kill-thread (simulated-doip-server-tcp-thread server))
  (when (simulated-doip-server-udp-thread server)
    (kill-thread (simulated-doip-server-udp-thread server))))
