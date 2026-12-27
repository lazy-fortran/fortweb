# fortweb delivery plan

fortweb is the one network package of the ecosystem, client and server.
FortUI keeps its asynchronous request interface and the browser's `fetch` and
calls fortweb natively.

## W1: base library

- [x] fx's general modules replaced by fortstd.

## W2: client and server on fortstd

- [x] Client with Content-Length and chunked bodies, time limits and event
      streams on Linux, macOS and Windows.
- [x] Server in one thread instead of forked processes.
- [x] FortShell and fx on the server, FortUI, fortscan and fortjam on the client.

Acceptance: the network tests of these packages pass on fortweb.

## W3: discovery

- [x] Datagrams (UDP) in fortstd.
- [x] mDNS queries for service discovery, moved from fortscan.

Acceptance: fortscan finds a scanner announced by a test responder.

## Open

- TLS without a C library, in the planned library `fortcrypt`.
- Redirects are left to the caller, who finds the header line `Location`.
