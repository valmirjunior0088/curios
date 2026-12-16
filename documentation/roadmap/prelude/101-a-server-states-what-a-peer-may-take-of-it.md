# A server states what a peer may take of it

**What breaks today.** A peer that does nothing but connect stops a server for good, and one that connects and waits holds its connection without end. A server of `/std` states how large a request may be and how long one may take to arrive, and nothing else: not how many connections it holds at once, nor how long a peer may hold one once its request is in. Instead a server holds as many connections as it states and each for as long as it states, so what a peer can take of it is written where the server is.

**Its next step is a decision**: the points under *Open*, which are the user's: the third and fifth settle stage 2, and the first, second and fourth stage 3. Stage 1 rests on *Settled* alone.

## What is wrong today

- **Nothing bounds the connections a server holds.** `Listener/serve` (`curios-prelude-build/std/tcp/Listener.crs`) accepts for as long as a peer connects, each connection a descriptor. With the compiler built from `bcfc4fdac`, a server allowed 64 descriptors and met by 60 peers that connect and wait ends with `serve` answering `other(24)`, and refuses a new peer once all 60 have left; allowed 1,024, or met by 5, it serves on.
- **The process is out of descriptors before the accept fails.** Where each connection's handler opens a file, 49 of those 60 peers are served, one is told `other(24)` by its handler, and then the server ends, 10 never accepted. A loop that waited and accepted again would keep a server whose handlers fail.
- **Any failed accept ends the server.** `serving` stops at the first, whatever it is, and `accept(2)` lists errors that are a queued connection's own and are to be treated "like EAGAIN by retrying": on Linux `ENETDOWN`, `EPROTO`, `ENOPROTOOPT`, `EHOSTDOWN`, `ENONET`, `EHOSTUNREACH`, `EOPNOTSUPP` and `ENETUNREACH`, beside `ECONNABORTED`. None was provoked here.
- **A server's bound on time ends with the request's arrival.** `timeout` (`curios-prelude-build/std/http/Server.crs`) covers the request and nothing after it. Against a server whose `timeout` is two seconds, a peer that says nothing is answered 408 and closed on at 2.1 s; one that asks for 32 MiB and reads none still holds its connection at 20 s, 3.8 MB waiting unsent; and one that takes its reply and then sends a byte every half second still holds its own at 20 s, since `quiet` starts again at each piece. A review saw a peer that connects under TLS and says nothing still connected after 20 s, the handshake standing before `timeout` begins; that one was not run again.
- **What a server states is the size of a message.** `Server` holds `limits`, `timeout` and `quiet`, and `Limits` four lengths.

## How peers answer it

- **How many connections.** Some state a bound and stop accepting at it, leaving the rest to the system's queue: [Ranch](https://ninenines.eu/docs/en/ranch/2.5/guide/listeners/) at 1,024 unless told otherwise, [Tomcat](https://tomcat.apache.org/tomcat-10.1-doc/config/http.html) by `maxConnections`, nginx by `worker_connections`, and Go where a program wraps its listener in [`netutil.LimitListener`](https://pkg.go.dev/golang.org/x/net/netutil). uvicorn accepts past its bound and answers 503. Go's `net/http`, hyper and axum, Node and Kestrel state none unless asked.
- **A failed accept.** Those that state no bound wait and accept again: Go for a wait that doubles from 5 ms to a second ([issue 66208](https://golang.org/issue/66208)), hyper and [axum](https://docs.rs/axum/0.8.9/src/axum/serve/listener.rs.html) for one second. The async-std book's [accept loop](https://book.async.rs/patterns/accept-loop) names what that leaves, connections that fail to open files while the listener sleeps, and bounds the connections as well.
- **How long.** Every one bounds the request's head. For what follows there are three shapes: a bound on the whole, as Go's `ReadTimeout` and `WriteTimeout` and Node's `requestTimeout`; one between two pieces, as nginx's [`client_body_timeout` and `send_timeout`](https://nginx.org/en/docs/http/ngx_http_core_module.html), which a peer sending a byte at a time outlasts; and a least pace, as Apache's [`RequestReadTimeout`](https://httpd.apache.org/docs/mod/mod_reqtimeout.html) with `MinRate` and Kestrel's [`MinRequestBodyDataRate` and `MinResponseDataRate`](https://learn.microsoft.com/aspnet/core/fundamentals/servers/kestrel/options), which lets a slow peer finish and ends one that trickles. Apache bounds a TLS handshake by a stage of its own, `handshake=`, off unless set, since 2.4.39, and within the head's before it.

## Settled

- **A server states how many connections it holds at once.** `Listener/serve` and `Listener/serve_tls` take the number, and `http/Server` holds it as a field beside `limits`, which `Server/default` states as it states the others.
- **At that number it accepts no more until one ends.** What connects meanwhile waits in the system's queue. No 503: answering one takes the descriptor the bound is there to keep.
- **A connection's own error is passed over by the host.** `socket_accept` (`curios-native/src/os_host.rs`) answers the next connection past an error `accept(2)` gives as one to retry, as it resumes an interrupted call. `/std/Io/Error` gains no name for it.
- **Any other failed accept ends the server with its failure, as `serve` documents today.** Running out of descriptors is then met only where the stated number is more than the process can hold, and the failure says so.
- **The TLS handshake stands within the request's bound, and the reading after a reply under one bound of its own**, which a new piece does not start again.
- **No waiting and accepting again.** It keeps a server whose handlers fail, on a figure nobody stated.

## Open

- **The reply's bound: the whole, between two pieces, or a least pace.** The whole is one figure and ends a slow reader of a large reply; between two pieces lets a peer that takes a byte at a time hold on; a least pace ends that peer and lets a slow one finish, at two figures, a grace and a rate. Recommended: the pace.
- **Whether a request's content is held to the same pace.** Today it shares the head's bound, so the 4 MiB `Limits/server` takes must arrive within `Server/default`'s thirty seconds.
- **The number `Server/default` states.** It stands below what a process may hold, 1,024 descriptors on a system as it is installed, by what a handler opens beside its connection.
- **Where `Listener/serve_tls` gets a bound for its handshake**: an argument of its own, or the upgrade made by what `http/Server` bounds.
- **How the accepting is held to the number**: as many branches as the number, each accepting, serving to its end and accepting again, which needs no count and has that many waits on one listener; or one branch that accepts where a count allows it.

## What it does not reach

A handler's own time, which a program bounds with `Io/timeout`. The work one request costs: the entry "A long decimal read into a number, or a large number written out, costs the square of its digits" stands for what a handler reads. A second request on a connection, which a server of `/std` does not read. A word to whoever runs the server when it is full, `/std` having nothing to say it with.

## Stages

1. **The host's accept passes over a connection's own error.** **Check.** A listener scripted to answer such an error and then a connection answers the connection; one scripted to answer a failure of its own answers that.
2. **A server holds as many connections as it states.** `Listener/serve`, `Listener/serve_tls`, `http/Server` and every caller in the suites. **Check.** A server that states 20, allowed 64 descriptors and met by 60 waiting peers, serves on: no handler is told the process is out of descriptors, and a new peer is accepted once one of the 20 leaves.
3. **A peer holds a connection no longer than the server states.** The handshake, the reply by what the first point under *Open* settles, and the reading after it. **Check.** Each of the four peers above is closed on within its bound, and a peer that reads its reply at the pace a server allows receives it whole.

## Verification and retirement

Verified by the two checks that count peers, run against the real host, and by a clock a test hands the server for the bounds on time. Retired with `tcp/Listener` and `http/Server` documenting what each states, and `curios-prelude-build/README.md` holding why a server stops accepting where a peer's server waits and accepts again.
