#lang info

(define name "doip")

;; Family DoIP package: the ISO 13400-2 transport layers (frames, the
;; TCP diagnostic client, UDP vehicle discovery, the simulated entity)
;; shared by the family's ECU tools. Extracted from FlashPilot's proven
;; implementation (2026-12-22) with the wire untangled: the flash
;; engine and the UDS processor stay product-side — the simulated
;; entity takes an injected request handler.

(define version "0.1")
(define collection 'multi)
(define deps '("base" "diag"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "Pure-Racket DoIP (ISO 13400-2): frame codec, TCP diagnostic client with routing activation and alive-check answering, UDP vehicle discovery, and a simulated DoIP entity with an injected handler")
(define pkg-authors '("turlamai"))
(define license 'AGPL-3.0)
