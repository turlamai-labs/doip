#lang racket/base

;; The DoIP wire: a buffered TCP frame reader/writer, the diagnostic
;; client (TCP connect + routing activation handshake, diagnostic
;; message exchange with alive-check answering, negative-acknowledgement
;; surfacing) and UDP vehicle discovery. Extracted from FlashPilot's
;; DoipClient.cs port; the receive path gains the timeout discipline
;; the family learned the hard way (a blocking read with no deadline
;; hangs the seat when a reply is lost).

(require racket/format
         racket/list
         racket/string
         racket/tcp
         racket/udp
         (only-in diag/support now-millis)
         "frame.rkt")

(provide (struct-out doip-client)
         make-doip-client
         doip-client-connect!
         doip-client-disconnect!
         doip-client-connected?
         doip-client-send-request!
         doip-client-receive-response!
         doip-client-discover
         doip-connection-error?)

;; ---- the frame reader ---------------------------------------------------------

;; Reads whatever bytes are available (blocking; the timeout wrapper
;; below owns the deadline). The frame reader reassembles frames.
(define (read-chunk! in)
  (define buffer (make-bytes 1024))
  (define n (read-bytes-avail! buffer in))
  (if (and n (not (eof-object? n)) (> n 0))
      (bytes->list (subbytes buffer 0 n))
      (doip-error "DoIP connection closed by peer.")))

(define (make-frame-reader in)
  (define buffer-box (box #f)) ; pending bytes or #f
  (lambda ()
    (let loop ()
      (define pending (unbox buffer-box))
      (define decode-input (or pending '()))
      (cond
        [(doip-try-decode decode-input)
         => (lambda (decoded)
              (define rest (list-tail decode-input (cdr decoded)))
              (set-box! buffer-box (and (not (null? rest)) rest))
              (car decoded))]
        [(> (length decode-input) (* 16 1024))
         (doip-error "DoIP receive buffer exhausted.")]
        [else
         (set-box! buffer-box (append decode-input (read-chunk! in)))
         (loop)]))))

(define (write-frame! out frame)
  (display (list->bytes (doip-frame->bytes frame)) out)
  (flush-output out))

;; A deadline-bounded call: Racket's port reads block indefinitely, so
;; the read runs in a worker thread and the caller reaps it on timeout
;; (the UDP discovery pattern, applied to the diagnostic receive).
(define (call-with-deadline thunk timeout-ms message)
  (define done (make-semaphore))
  (define result-box (box #f))
  (define raised-box (box #f))
  (define worker
    (thread
     (lambda ()
       (with-handlers
           ([exn:fail?
             (lambda (e) (set-box! raised-box e) (semaphore-post done))])
         (set-box! result-box (thunk))
         (semaphore-post done)))))
  (define finished? (sync/timeout (/ timeout-ms 1000.0) done))
  (cond
    [finished?
     (define raised (unbox raised-box))
     (if raised (raise raised) (unbox result-box))]
    [else
     (kill-thread worker)
     (doip-error (format "~a (no reply within ~a ms)" message timeout-ms))]))

;; ---- DoipClient ------------------------------------------------------------------

(struct doip-client (tester-address ecu-address
                     in-box out-box reader-box connected-box mutex))

(define (make-doip-client tester-address ecu-address)
  (doip-client tester-address ecu-address (box #f) (box #f) (box #f) (box #f)
               (make-semaphore 1)))

(define (with-client-mutex c proc)
  (semaphore-wait/enable-break (doip-client-mutex c))
  (dynamic-wind void proc (lambda () (semaphore-post (doip-client-mutex c)))))

;; Connects TCP, then performs the routing activation handshake.
(define (doip-client-connect! c host [port doip-port])
  (with-client-mutex
   c
   (lambda ()
     (unless (unbox (doip-client-connected-box c))
       (define-values (in out)
         (tcp-connect host port))
       (set-box! (doip-client-in-box c) in)
       (set-box! (doip-client-out-box c) out)
       (set-box! (doip-client-reader-box c) (make-frame-reader in))
       (write-frame! out (make-doip-frame-routing-activation-request
                          (doip-client-tester-address c)))
       (define response (call-with-deadline
                         (unbox (doip-client-reader-box c))
                         7000
                         "Routing activation did not answer"))
       (unless (= (doip-frame-type response) pt-routing-activation-response)
         (doip-error
          (format "Unexpected routing activation response type ~a."
                  (doip-payload-type-name (doip-frame-type response)))))
       (define code (list-ref (doip-frame-payload response) 4))
       (unless (memq code (list routing-accepted routing-confirmed
                                routing-already-active))
         (doip-error
          (format "Routing activation denied (~a)."
                  (doip-routing-code-name code))))
       (set-box! (doip-client-connected-box c) #t)))))

;; Disconnects and forgets the link; safe on a half-dead client.
(define (doip-client-disconnect! c)
  (with-client-mutex
   c
   (lambda ()
     (when (unbox (doip-client-connected-box c))
       (with-handlers ([exn:fail? (lambda (_) (void))])
         (close-input-port (unbox (doip-client-in-box c))))
       (with-handlers ([exn:fail? (lambda (_) (void))])
         (close-output-port (unbox (doip-client-out-box c)))))
     (set-box! (doip-client-in-box c) #f)
     (set-box! (doip-client-out-box c) #f)
     (set-box! (doip-client-reader-box c) #f)
     (set-box! (doip-client-connected-box c) #f))))

(define (doip-client-connected? c)
  (unbox (doip-client-connected-box c)))

;; Connection-class transport errors are the only ones a reconnect
;; policy may retry: the TCP link died or the peer refused it. UDS
;; negative responses, NACKs and protocol errors are never transport
;; errors — retrying those belongs to the product's policy, not here.
(define (doip-connection-error? e)
  (or (exn:fail:network? e)
      (and (exn:fail? e)
           (regexp-match?
            #px"closed by peer|no reply within|broken pipe|port closed|not currently enabled|Connection refused|Connection timed out|ETIMEDOUT|ECONNRESET|EPIPE|error reading from stream port|error writing to stream port|aborted by the software|win_err=10053|win_err=10054"
            (exn-message e)))))

(define (doip-client-send-request! c request)
  (unless (unbox (doip-client-connected-box c))
    (doip-error "DoIP client is not connected."))
  (write-frame! (unbox (doip-client-out-box c))
                (make-doip-frame-diagnostic-message
                 (doip-client-tester-address c)
                 (doip-client-ecu-address c)
                 request)))

;; The receive default budget: P2* can legally reach 5 s, so 7 s is the
;; honest ceiling (the caller can tighten it per call).
(define default-receive-timeout-ms 7000)

(define (doip-client-receive-response! c
                                       #:timeout-ms [timeout-ms default-receive-timeout-ms])
  (unless (unbox (doip-client-connected-box c))
    (doip-error "DoIP client is not connected."))
  (define out (unbox (doip-client-out-box c)))
  (call-with-deadline
   (lambda ()
     (let loop ()
       (define frame ((unbox (doip-client-reader-box c))))
       (cond
         [(= (doip-frame-type frame) pt-diagnostic-message)
          (if (and (doip-diagnostic-target frame)
                   (= (doip-diagnostic-target frame)
                      (doip-client-tester-address c)))
              (doip-diagnostic-user-data frame)
              (loop))]
         [(= (doip-frame-type frame) pt-diagnostic-negative-acknowledgement)
          (doip-error
           (format "DoIP negative acknowledgement (code 0x~a)."
                   (~r (if (> (length (doip-frame-payload frame)) 4)
                           (list-ref (doip-frame-payload frame) 4)
                           0)
                       #:base 16 #:min-width 2 #:pad-string "0")))]
         [(= (doip-frame-type frame) pt-alive-check-request)
          (write-frame! out (doip-frame pt-alive-check-response '(#x00 #x00)))
          (loop)]
         [(= (doip-frame-type frame) pt-generic-header-nack)
          (doip-error "DoIP generic header negative acknowledgement.")]
         [else (loop)])))
   timeout-ms
   "The ECU did not answer"))

;; ---- UDP vehicle discovery ---------------------------------------------------------

;; Bounded UDP receive: Racket's udp-receive! blocks indefinitely, so
;; the discovery window polls in a worker thread and reaps it on
;; timeout.
(define (udp-receive-with-timeout sock buffer seconds)
  (define result-box (box #f))
  (define done (make-semaphore))
  (define worker
    (thread
     (lambda ()
       (with-handlers ([exn:fail? (lambda (_) (void))])
         (define-values (len hostname port*) (udp-receive! sock buffer))
         (set-box! result-box (list len hostname port*))
         (semaphore-post done)))))
  (sync/timeout seconds done)
  (kill-thread worker)
  (unbox result-box))

;; UDP vehicle discovery: loopback unicast first (simulators bind
;; loopback only), then LAN broadcast; every valid answer inside the
;; window returns.
(define (doip-client-discover [window-ms 500])
  ;; Every leg is best-effort: a host without a broadcast route, no
  ;; free port or a blocked socket still yields an empty discovery
  ;; result instead of a hard error.
  (define sock
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (define s (udp-open-socket))
      (udp-bind! s #f 0)
      s))
  (define request
    (list->bytes
     (doip-frame->bytes (make-doip-frame-vehicle-identification-request))))
  (when sock
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (udp-send-to sock "127.0.0.1" doip-port request))
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (udp-send-to sock "255.255.255.255" doip-port request)))

  (define identities '())
  (define deadline (+ (now-millis) window-ms))
  (define receive-buffer (make-bytes 2048))
  (let loop ()
    (when (and sock (< (now-millis) deadline))
      (define-values (len hostname port*)
        (with-handlers ([exn:fail? (lambda (_) (values 0 #f 0))])
          (udp-receive!* sock receive-buffer)))
      (cond
        [(and len (> len 0))
         (define decoded
           (with-handlers ([exn:fail:doip? (lambda (_) #f)])
             (doip-try-decode
              (bytes->list (subbytes receive-buffer 0 len)))))
         (when (and decoded
                    (= (doip-frame-type (car decoded))
                       pt-vehicle-identification-response)
                    (>= (length (doip-frame-payload (car decoded))) 21))
           (define payload (doip-frame-payload (car decoded)))
           (define vin
             (string-trim
              (bytes->string/latin-1 (list->bytes (take payload 17)))
              #px"[\0 ]+"))
           (define logical (bytes-u16-be payload 17))
           (set! identities
                 (cons (doip-vehicle-identity vin logical hostname)
                       identities)))
         (loop)]
        [else (loop)])))
  (when sock (udp-close sock))
  (reverse identities))
