# doip — DoIP (ISO 13400-2) in pure Racket

**English** · [中文](README.zh-CN.md)

`doip` is the family DoIP package: the automotive Ethernet diagnostic
transport shared by the family's ECU tools — the workbench and the
flasher — so both reach vehicles over the same wire. Extracted from
FlashPilot's proven implementation with the wire untangled: the flash
engine and the UDS processor stay product-side.

Currently shipped:

- **`doip/frame`** — the ISO 13400-2 frame codec (version 0x02 /
  inverse 0xFD, 8-byte big-endian header), partial-byte decoding with
  reassembly hints, the diagnostic-message / routing-activation /
  vehicle-identification constructors, and the payload-type /
  routing-code name faces.
- **`doip/wire`** — the buffered TCP frame reader/writer, the
  diagnostic client (TCP connect with the routing-activation
  handshake, diagnostic exchange with automatic alive-check
  answering, negative-acknowledgement surfacing) and UDP vehicle
  discovery (loopback unicast then LAN broadcast, best-effort legs).
  Every receive runs under an explicit deadline — a blocking port
  read with no budget hangs the seat when a reply is lost (the
  family learned this the hard way over ISO-TP).
- **`doip/sim`** — the simulated DoIP entity: answers UDP discovery,
  one routing activation per connection, serves diagnostics through
  an **injected handler** (`request → (response . delay-ms)` or `#f`
  to stay silent). A `#:close-on-reset?` entity takes its TCP link
  down on EcuReset and refuses connections for a window — the model
  of an ECU rebooting into a boot loader.
- **`doip/channel`** — the reconnecting channel: connect + activate
  once, UDS over diagnostic messages (`doip-channel-request` drives
  the diag package's UDS client), connection-class errors retry the
  whole round trip inside a fresh client; UDS failures pass through
  to the product's policy.

Neutral surface rules (the family discipline):

- Errors raise `exn:fail:doip` at the package boundary; products wrap
  them into their own stable keys. `doip-connection-error?` separates
  transport death (retryable) from protocol answers (never retried
  here).

## Install

```sh
raco pkg install git+https://github.com/turlamai-labs/doip.git
```

Depends on the family [`diag`](https://github.com/turlamai-labs/diag)
package (the UDS client pair).

## License

AGPL-3.0 (see [LICENSE](LICENSE)).
