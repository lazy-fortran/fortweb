# fortweb delivery plan

fortweb becomes the one native network package of the ecosystem, client and
server. FortUI keeps its asynchronous request interface and the browser's
`fetch` path and calls fortweb natively. FortUI's `fortui_net_posix` and the
native side of `fortui_http`, and fortscan's sockets, move here without copies
left behind.

## W1: base library

- [ ] fx's general modules replaced by fortstd.

## W2: client

- [ ] HTTP/1.1 client: Content-Length and chunked bodies, redirects through
      `Location`, timeouts, server-sent event streams.
- [ ] Name lookup that does not block the caller.
- [ ] Linux and macOS (BSD sockets), later Windows.
- [ ] FortUI's native requests and fortscan's eSCL client on it.

Acceptance: FortUI's `test_net` and fortscan's eSCL tests pass unchanged on
fortweb, against a forked test server, on Linux and on faepmac1.

## W3: discovery

- [ ] mDNS queries for service discovery, moved from fortscan.

Acceptance: fortscan finds a scanner announced by a test responder.

## Open

- TLS without a C library.
