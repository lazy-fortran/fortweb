# fortweb

HTTP client and server in Fortran for Linux, macOS and Windows, on the system
interface of [fortstd](https://github.com/lazy-fortran/fortstd), without C.

| Module | Contents |
| --- | --- |
| `fortweb_fetch` | Thousands of requests at once in one thread, on connections that stay open |
| `fortweb_client` | Requests with http and https over one connection that stays open, each with a time limit and one for a line on which nothing moves |
| `fortweb_hub` | Server on several cores for thousands of connections, with streams, events and compressed answers |
| `fortweb_static` | Pages from memory and files of any size from the disk, also in parts (`Range`) |
| `fortweb_cover` | The place for encryption between a client or the hub and the network |
| `fortweb_tls` | The TLS client of [fortcrypt](https://github.com/lazy-fortran/fortcrypt) as such a cover |
| `fortweb_server` | Server that waits for all connections at once in one thread, with event streams |
| `fortweb_files` | Answers from files below a folder, with content types and SHA-256 validators |
| `fortweb_events` | Server-sent events, written and read |
| `fortweb_message` | HTTP/1.1 messages as texts, read from pieces of any size, without connections |
| `fortweb_services` | Search for printers, scanners and other services in the local network |
| `fortweb_url` | Parts of a URL, codes such as `%20`, values in a query |

It builds with fo, fpm and CMake (target `fortweb::fortweb`), with gfortran and
LLVM Flang.

A client:

```fortran
type(http_message_t) :: request, answer
type(status_t) :: status

request%method = 'POST'
request%body = '{"a":1}'
call request%set('Content-Type', 'application/json')
call web_ask('http://127.0.0.1:8080/items', request, answer, status)
if (status%ok()) print *, answer%status, answer%body
```

For https the server has to prove its name to an authority of the system, or to those in `trust`:

```fortran
type(trust_t), target :: trust                  ! of fortcrypt
type(web_client_t) :: client

call trust_system(trust, status)
call web_ask('https://example.org/', request, answer, status, trust=trust)
call client_open(client, 'example.org', 443, tls_cover, c_loc(trust))   ! for many requests
```

Many requests at once:

```fortran
type(web_fetcher_t) :: fetcher
type(fetch_request_t) :: request
type(fetch_answer_t) :: answer

call fetch_open(fetcher, status, allows=is_public)  ! asked for each address
request%url = 'http://127.0.0.1:8080/items'
request%tag = 17
call fetch_start(fetcher, request)                  ! returns at once
...
call fetch_next(fetcher, answer, found, limit=1000000000_int64)
if (found) print *, answer%tag, answer%status%ok(), answer%code, answer%body
```

`fetch_limits_t` has the limits. A body that is cut or ends too early has
`is_whole = .false.`, a redirect is an answer like any other, and a request that
does no harm twice is repeated once if the server had just closed a resting
connection. With `cover=tls_cover, cover_context=c_loc(trust)` it opens https too.

A server on several cores:

```fortran
type(web_hub_t) :: hub

call hub_open(hub, answer, status, port=8080)
...
call hub_tell(hub, 'news', '{"pages":17}')      ! to all who follow this channel
call hub_close(hub)

subroutine answer(exchange)                     ! in a module, called by several threads
    type(exchange_t), intent(inout) :: exchange

    select case (exchange%path)
    case ('/')
        call exchange%reply(200, 'text/html; charset=utf-8', page)
    case ('/search')
        exchange%later => search                ! it takes longer, so a worker calls it
    case ('/events')
        exchange%channel = 'news'               ! the answer goes on with server-sent events
    case default
        call exchange%reply(404, 'text/plain', 'not found')
    end select
end subroutine answer
```

`exchange%query`, `exchange%header`, `form_value` and `exchange%body` have the
request. `exchange%set` adds a header line. A body of any size goes through an
extension of `web_flow_t`, in both directions. `web_limits_t` has the limits for
time, size and number, and `hub_numbers` counts requests and their delays.
`assets_load` and `assets_reply`
answer from memory, `file_reply` from the disk. Programs need `-frecursive`.

A server in one thread:

```fortran
type(web_server_t) :: server
type(web_event_t) :: event
type(http_message_t) :: answer
type(status_t) :: status

call web_open(server, status, port=8080)
do while (status%ok())
    call web_wait(server, event, status)
    if (event%kind /= WEB_REQUEST) cycle
    call file_answer(event%request, '/srv/site', answer)
    call web_answer(server, event%guest, answer)
end do
```

`web_stream` answers with an event stream, `web_tell` sends an event to one or
all of them, and `web_watch` reports changes in a folder. A request may be
answered later than the next one.

## Limits

- The servers do not encrypt. A reverse proxy in front of them does that until
  a library extends `web_cover_t` for servers.
- Nobody outside has reviewed fortcrypt. Use https for public pages and not to
  protect secrets.
- A long calculation between two calls of `web_wait` holds up all connections of
  `fortweb_server`, one in `answer` those of its loop. In both servers
  a runtime error ends the server. Let the system start it again.
- Several threads can each use a client of their own. They must not call the
  functions that return text of any length, such as `answer%header` or `str`:
  gfortran keeps the length of such a result in one place for all threads.

Build and test with [fo](https://github.com/lazy-fortran/fo): `fo test`. The
sources are compiled with bounds checks in every profile.
