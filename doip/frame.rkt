#lang racket/base

;; DoIP frames (ISO 13400-2:2019): version 0x02, inverse 0xFD, an
;; 8-byte header (version, inverse, type u16, length u32, big endian).
;; Byte-faithful extraction from FlashPilot's proven port of
;; DoipFrame.cs.

(require racket/format
         racket/list)

(provide (struct-out exn:fail:doip)
         doip-error
         (struct-out doip-frame)
         (struct-out doip-vehicle-identity)
         doip-port
         doip-frame->bytes
         doip-try-decode
         make-doip-frame-diagnostic-message
         make-doip-frame-routing-activation-request
         make-doip-frame-vehicle-identification-request
         doip-diagnostic-target
         doip-diagnostic-user-data
         doip-payload-type-name
         doip-routing-code-name
         ;; payload type and routing codes (the wire and the simulator
         ;; speak them; products should use the name faces above)
         pt-generic-header-nack
         pt-vehicle-identification-request
         pt-vehicle-identification-response
         pt-routing-activation-request
         pt-routing-activation-response
         pt-alive-check-request
         pt-alive-check-response
         pt-diagnostic-message
         pt-diagnostic-positive-acknowledgement
         pt-diagnostic-negative-acknowledgement
         routing-accepted
         routing-confirmed
         routing-already-active
         ;; big-endian helpers (the wire and simulator reuse them)
         u16-be
         u32-be
         bytes-u16-be
         bytes-u32-be)

(struct exn:fail:doip exn:fail () #:transparent)

(define (doip-error message)
  (raise (exn:fail:doip message (current-continuation-marks))))

(struct doip-frame (type payload) #:transparent)
(struct doip-vehicle-identity (vin logical-address ip-address) #:transparent)

(define doip-port 13400)
(define protocol-version #x02)
(define inverse-version #xFD)
(define header-length 8)

;; payload types
(define pt-generic-header-nack #x0000)
(define pt-vehicle-identification-request #x0001)
(define pt-vehicle-identification-response #x0004)
(define pt-routing-activation-request #x0005)
(define pt-routing-activation-response #x0006)
(define pt-alive-check-request #x0007)
(define pt-alive-check-response #x0008)
(define pt-diagnostic-message #x8001)
(define pt-diagnostic-positive-acknowledgement #x8002)
(define pt-diagnostic-negative-acknowledgement #x8003)

;; routing activation response codes
(define routing-accepted #x10)
(define routing-confirmed #x11)
(define routing-already-active #x12)

(define (u16-be v)
  (list (bitwise-and (arithmetic-shift v -8) #xFF) (bitwise-and v #xFF)))

(define (u32-be v)
  (list (bitwise-and (arithmetic-shift v -24) #xFF)
        (bitwise-and (arithmetic-shift v -16) #xFF)
        (bitwise-and (arithmetic-shift v -8) #xFF)
        (bitwise-and v #xFF)))

(define (bytes-u16-be data offset)
  (+ (* 256 (list-ref data offset)) (list-ref data (add1 offset))))

(define (bytes-u32-be data offset)
  (+ (* 16777216 (list-ref data offset))
     (* 65536 (list-ref data (add1 offset)))
     (* 256 (list-ref data (+ offset 2)))
     (list-ref data (+ offset 3))))

(define (doip-frame->bytes frame)
  (append (list protocol-version inverse-version)
          (u16-be (doip-frame-type frame))
          (u32-be (length (doip-frame-payload frame)))
          (doip-frame-payload frame)))

;; Attempts to decode one frame from the available bytes; answers
;; (cons frame consumed) or #f when more bytes are needed; raises the
;; family error on a malformed header.
(define (doip-try-decode available)
  (if (< (length available) header-length)
      #f
      (let ([version (list-ref available 0)]
            [inverse (list-ref available 1)])
        (unless (and (= version protocol-version) (= inverse inverse-version))
          (doip-error
           (format "Invalid DoIP header version ~a/~a."
                   (~r version #:base 16 #:min-width 2 #:pad-string "0")
                   (~r inverse #:base 16 #:min-width 2 #:pad-string "0"))))
        (let* ([type (bytes-u16-be available 2)]
               [length* (bytes-u32-be available 4)])
          (if (< (length available) (+ header-length length*))
              #f
              (cons (doip-frame
                     type
                     (list-tail (take available (+ header-length length*))
                                header-length))
                    (+ header-length length*)))))))

(define (make-doip-frame-diagnostic-message source target user-data)
  (doip-frame pt-diagnostic-message
              (append (u16-be source) (u16-be target) user-data)))

(define (make-doip-frame-routing-activation-request
         source-address [activation-type #x00])
  (doip-frame pt-routing-activation-request
              (append (u16-be source-address) (list activation-type 0 0 0 0))))

(define (make-doip-frame-vehicle-identification-request)
  (doip-frame pt-vehicle-identification-request '()))

(define (doip-diagnostic-target frame)
  (if (and (= (doip-frame-type frame) pt-diagnostic-message)
           (>= (length (doip-frame-payload frame)) 4))
      (bytes-u16-be (doip-frame-payload frame) 2)
      #f))

(define (doip-diagnostic-user-data frame)
  (if (and (= (doip-frame-type frame) pt-diagnostic-message)
           (>= (length (doip-frame-payload frame)) 4))
      (list-tail (doip-frame-payload frame) 4)
      '()))

;; Human names for the payload types and routing codes (the console's
;; transcript face).
(define payload-type-names
  (hash pt-generic-header-nack "genericHeaderNack"
        pt-vehicle-identification-request "vehicleIdentificationRequest"
        pt-vehicle-identification-response "vehicleIdentificationResponse"
        pt-routing-activation-request "routingActivationRequest"
        pt-routing-activation-response "routingActivationResponse"
        pt-alive-check-request "aliveCheckRequest"
        pt-alive-check-response "aliveCheckResponse"
        pt-diagnostic-message "diagnosticMessage"
        pt-diagnostic-positive-acknowledgement "diagnosticPositiveAck"
        pt-diagnostic-negative-acknowledgement "diagnosticNegativeAck"))

(define (doip-payload-type-name type)
  (hash-ref payload-type-names type
             (format "0x~a" (~r type #:base 16 #:min-width 4
                               #:pad-string "0"))))

(define (doip-routing-code-name code)
  (case code
    [(#x10) "routingAccepted"]
    [(#x11) "routingConfirmed"]
    [(#x12) "routingAlreadyActive"]
    [else (format "0x~a" (~r code #:base 16 #:min-width 2
                             #:pad-string "0"))]))
