#lang racket/base

;; DoIP frames: round trips through the ISO 13400-2 wire codec, header
;; validation, the constructors, and the name faces.

(module+ test
  (require racket/list
           rackunit
           "frame.rkt")

  (test-case "frame round trip through bytes"
    (define f (make-doip-frame-diagnostic-message #x0E00 #x0E10 '(#x22 #xF1 #x90)))
    (define wire (doip-frame->bytes f))
    (check-equal? (take wire 8)
                  '(#x02 #xFD #x80 #x01 #x00 #x00 #x00 #x07))
    (define decoded (doip-try-decode wire))
    (check-true (and decoded #t))
    (check-equal? (doip-frame-type (car decoded)) #x8001)
    (check-equal? (doip-frame-payload (car decoded))
                  '(#x0E #x00 #x0E #x10 #x22 #xF1 #x90))
    (check-equal? (cdr decoded) 15))

  (test-case "partial bytes wait for more"
    (check-false (doip-try-decode '(#x02 #xFD #x80)))
    (check-false (doip-try-decode
                  '(#x02 #xFD #x80 #x01 #x00 #x00 #x00 #x07 #x0E))))

  (test-case "a malformed header raises the family error"
    (check-exn exn:fail:doip?
               (lambda () (doip-try-decode '(#x01 #xFD #x00 #x00 #x00 #x00 #x00 #x00))))
    (check-exn exn:fail:doip?
               (lambda ()
                 (doip-try-decode '(#x02 #xFE #x00 #x00 #x00 #x00 #x00 #x00)))))

  (test-case "constructors and accessors"
    (define ra (make-doip-frame-routing-activation-request #x0E80))
    (check-equal? (doip-frame->bytes ra)
                  '(#x02 #xFD #x00 #x05 #x00 #x00 #x00 #x07
                        #x0E #x80 #x00 #x00 #x00 #x00 #x00))
    (check-equal? (doip-frame->bytes
                   (make-doip-frame-vehicle-identification-request))
                  '(#x02 #xFD #x00 #x01 #x00 #x00 #x00 #x00))
    (define dm (make-doip-frame-diagnostic-message #x0E00 #x0E10 '(#x10 #x03)))
    (check-equal? (doip-diagnostic-target dm) #x0E10)
    (check-equal? (doip-diagnostic-user-data dm) '(#x10 #x03))
    ;; Non-diagnostic frames answer #f / empty, never errors.
    (check-false (doip-diagnostic-target ra))
    (check-equal? (doip-diagnostic-user-data ra) '()))

  (test-case "the name faces"
    (check-equal? (doip-payload-type-name #x8001) "diagnosticMessage")
    (check-equal? (doip-payload-type-name #x1234) "0x1234")
    (check-equal? (doip-routing-code-name #x10) "routingAccepted")
    (check-equal? (doip-routing-code-name #x99) "0x99")))
