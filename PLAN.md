# fortweb delivery plan

fortweb is the one network package of the ecosystem, client and server.
FortUI keeps its asynchronous request interface and the browser's `fetch` and
calls fortweb natively.

## W1: base library

- [x] fortsched's general modules replaced by fortstd.

## W2: client and server on fortstd

- [x] Client with Content-Length and chunked bodies, time limits and event
      streams on Linux, macOS and Windows.
- [x] Server in one thread instead of forked processes.
- [x] FortShell and fortsched on the server, FortUI, fortscan and fortjam on the client.

Acceptance: the network tests of these packages pass on fortweb.

## W3: discovery

- [x] Datagrams (UDP) in fortstd.
- [x] mDNS queries for service discovery, moved from fortscan.

Acceptance: fortscan finds a scanner announced by a test responder.

## Open

- TLS without a C library, in the planned library `fortcrypt`.
- Redirects are left to the caller, who finds the header line `Location`.

## Role in the stack

By the [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md) fortweb carries HTTP for every service: `dat serve`, tasks of fortsched, S3, model servers and web services.

- [ ] Values as streams of any size without a copy in memory, with parts (`Range`) and conditions (`If-Match`, `If-None-Match`).
- [x] Several cores for one server, each with its own connections.
- [ ] Measured against nginx and MinIO: throughput, median and slowest 1 % of the waiting times.
