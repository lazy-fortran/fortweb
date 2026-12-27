# fortweb

HTTP client and server in Fortran for Linux, macOS and Windows, on the system
interface of [fortstd](https://github.com/lazy-fortran/fortstd), without C.

| Module | Contents |
| --- | --- |
| `fortweb_client` | Requests over one connection that stays open, each with a time limit |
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

A server:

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

- Nothing is encrypted. A reverse proxy in front of the server does that.
- A long calculation between two calls of `web_wait` holds up all connections,
  and a runtime error ends the server. Let the system start it again.
- Several threads can each use a client of their own. They must not call the
  functions that return text of any length, such as `answer%header` or `str`:
  gfortran keeps the length of such a result in one place for all threads.

Build and test with [fo](https://github.com/lazy-fortran/fo): `fo test`. The
sources are compiled with bounds checks in every profile.
