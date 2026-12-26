# A server states what a peer may take of it

**What breaks today.** A peer that does nothing but connect stops a server for good, and one that connects and waits holds its connection without end. A server of `/std` states how large a request may be and how long one may take to arrive, and nothing else: not how many connections it holds at once, nor how long a peer may hold one once its request is in. Instead a server holds as many connections as it states and each for as long as it states, so what a peer can take of it is written where the server is.

**Its next step is a delivery**: stage 1.

## What is wrong today

- **Nothing bounds the connections a server holds.** `Listener/serve` (`curios-prelude-build/std/tcp/Listener.crs`) accepts for as long as a peer connects, each connection a descriptor. With the compiler built from `bcfc4fdac`, a server allowed 64 descriptors and met by 60 peers that connect and wait ends with `serve` answering `other(24)`, and refuses a new peer once all 60 have left; allowed 1,024, or met by 5, it serves on.
- **The process is out of descriptors before the accept fails.** Where each connection's handler opens a file, 49 of those 60 peers are served, one is told `other(24)` by its handler, and then the server ends, 10 never accepted. A loop that waited and accepted again would keep a server whose handlers fail.
- **Any failed accept ends the server.** `serving` stops at the first, whatever it is, and `accept(2)` lists errors that are a queued connection's own and are to be treated "like EAGAIN by retrying": on Linux `ENETDOWN`, `EPROTO`, `ENOPROTOOPT`, `EHOSTDOWN`, `ENONET`, `EHOSTUNREACH`, `EOPNOTSUPP` and `ENETUNREACH`, beside `ECONNABORTED`. None was provoked here.
- **A server's bound on time ends with the request's arrival.** `timeout` (`curios-prelude-build/std/http/Server.crs`) covers the request and nothing after it. Against a server whose `timeout` is two seconds, a peer that says nothing is answered 408 and closed on at 2.1 s; one that asks for 32 MiB and reads none still holds its connection at 20 s, 3.8 MB waiting unsent; and one that takes its reply and then sends a byte every half second still holds its own at 20 s, since `quiet` starts again at each piece. Under TLS the handshake stands before `timeout` begins: with the compiler built from `40193873b` and `Server/serve_tls` at the same two seconds, a peer that connects and says nothing, and one that sends the first three bytes of a greeting, are both still connected at 12 s, where one that finishes the handshake and then says nothing is closed on at 2.1 s. Other peers are answered at once meanwhile.
- **What a server states is the size of a message.** `Server` holds `limits`, `timeout` and `quiet`, and `Limits` four lengths.

## How peers answer it

- **How many connections.** Some state a bound and stop accepting at it, leaving the rest to the system's queue: [Ranch](https://ninenines.eu/docs/en/ranch/2.5/guide/listeners/) at 1,024 unless told otherwise, [Tomcat](https://tomcat.apache.org/tomcat-10.1-doc/config/http.html) by `maxConnections`, nginx by `worker_connections`, and Go where a program wraps its listener in [`netutil.LimitListener`](https://pkg.go.dev/golang.org/x/net/netutil). uvicorn accepts past its bound and answers 503. Go's `net/http`, hyper and axum, Node and Kestrel state none unless asked.
- **A failed accept.** Those that state no bound wait and accept again: Go for a wait that doubles from 5 ms to a second ([issue 66208](https://golang.org/issue/66208)), hyper and [axum](https://docs.rs/axum/0.8.9/src/axum/serve/listener.rs.html) for one second. The async-std book's [accept loop](https://book.async.rs/patterns/accept-loop) names what that leaves, connections that fail to open files while the listener sleeps, and bounds the connections as well.
- **How long.** Every one bounds the request's head. For what follows there are three shapes: a bound on the whole, as Go's `ReadTimeout` and `WriteTimeout` and Node's `requestTimeout`; one between two pieces, as nginx's [`client_body_timeout` and `send_timeout`](https://nginx.org/en/docs/http/ngx_http_core_module.html), which a peer sending a byte at a time outlasts; and a least pace, as Apache's [`RequestReadTimeout`](https://httpd.apache.org/docs/mod/mod_reqtimeout.html) with `MinRate` and Kestrel's [`MinRequestBodyDataRate` and `MinResponseDataRate`](https://learn.microsoft.com/aspnet/core/fundamentals/servers/kestrel/options), which lets a slow peer finish and ends one that trickles. Apache bounds a TLS handshake by a stage of its own, `handshake=`, off unless set, since 2.4.39, and within the head's before it.

## The design

Settled by the user on 2026-12-22. Every figure below is a field of `http/Server` or an argument of a listener, so a program states its own; `Server/default` holds one of each to start from.

- **A server states how many connections it holds at once.** `Listener/serve` and `Listener/serve_tls` take the number, and `http/Server` holds it as `connections`, beside `limits`. At that number it accepts no more until one ends, and what connects meanwhile waits in the system's queue. No 503: answering one takes the descriptor the bound is there to keep.
- **One branch accepts, and a count says when.** A branch that accepts a connection starts the next to accept only while fewer than the stated number are held, and a connection that ends starts it where none is accepting.
- **An accept that fails is tried again when a connection ends, and ends the server only where none is open.** Running out of descriptors is then being full at fewer than the stated number. No error is told from another, and nothing waits for a figure nobody stated. The connections still open are served to their end either way, as they are today.
- **A connection's own error is passed over by the host.** `socket_accept` (`curios-native/src/os_host.rs`) answers the next connection past an error `accept(2)` gives as one to retry, as it resumes an interrupted call, so a peer that leaves early ends no server that holds nothing else. `/std/Io/Error` gains no name for it.
- **A peer is held to a pace.** A peer that has moved some octets since a phase began has had no longer than `timeout`, and `pace` more for each KiB of them. The phases are the request's arrival, the reply, and the reading after it; the handler's own time is in none. `timeout` is the field a server states today, and `pace` is a new one. `quiet` stays what closes early on a peer that has nothing more to send.
- **What has moved is counted, never what is to come.** A bound worked out from a length would let a peer that asks for 32 MiB and reads none of it hold its connection for the time the whole would take.
- **A phase is watched from beside it.** The connection is read and written through a stream that counts its octets and writes in pieces, and a branch beside the phase sleeps until the time the count allows, looks again, and ends the phase once that time has passed. It stands where `answer` calls `Io/timeout` today.
- **A TLS handshake is bounded by an argument of `Listener/serve_tls`**, since a server of any protocol has the same gap, and `http/Server` hands it its own `timeout`.
- **What `Server/default` states**: `timeout` as today, thirty seconds; a `pace` of a second for each KiB, twice Apache's least pace and four times Kestrel's; and 100 `connections`. A server of `/std` answers one request a connection, so that is the number of requests in hand, as Tomcat's 200 threads are. With a file opened by each handler it stays under 256 descriptors, what macOS lets a process hold unless told otherwise, and Linux 1,024.

**Rejected.**

- **A bound on the whole**, which ends a slow reader of a large reply, and **one between two pieces**, which a peer sending an octet at a time outlasts.
- **As many accepting branches as the number**, which needs no count and leaves that many waits on one listener, each woken by every peer.
- **Waiting a fixed time and accepting again**, as Go, hyper and axum do: a figure nobody stated, during which a server that could accept does not.
- **A `timeout` and a `pace` for each phase**: a program that needs them apart asks for it, and the fields are split then.

## What it does not reach

A handler's own time, which a program bounds with `Io/timeout`. The work one request costs: the entry "A long decimal read into a number, or a large number written out, costs the square of its digits" stands for what a handler reads. A second request on a connection, which a server of `/std` does not read. A word to whoever runs the server when it is full, `/std` having nothing to say it with.

## Stages

1. **The host's accept passes over a connection's own error.** **Check.** A listener scripted to answer such an error and then a connection answers the connection; one scripted to answer a failure of its own answers that.
2. **A server holds as many connections as it states.** `Listener/serve`, `Listener/serve_tls`, `http/Server` and every caller in the suites. **Check.** A server that states 20, allowed 64 descriptors and met by 60 waiting peers, serves on: no handler is told the process is out of descriptors, and a new peer is accepted once one of the 20 leaves. One that states more than the process can hold serves on as well, and one whose accept fails while it holds no connection ends with the failure.
3. **A peer holds a connection no longer than the server states.** The pace over the three phases, and the handshake's bound. **Check.** Each of the four peers above is closed on within its bound; a peer that reads its reply at the pace a server allows receives it whole; one that states a long content and sends none is answered 408 at `timeout`; and a handler slower than `timeout` is not ended.

## Verification and retirement

Verified by the two checks that count peers, run against the real host, and by a clock a test hands the server for the bounds on time. Retired with `tcp/Listener` and `http/Server` documenting what each states, and `curios-prelude-build/README.md` holding why a server tries a failed accept again when a connection ends, where a peer's waits a fixed time, and why a pace counts what has moved.
