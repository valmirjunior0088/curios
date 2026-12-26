# A server states what a peer may take of it

**What breaks today.** A peer that connects and waits can hold its connection without end, and a few of them hold every connection a server has. A server of `/std` states how many it holds, how large a request may be and how long one may take to arrive, and not how long a peer may hold a connection once its request is in. Instead a server holds each for as long as it states, so what a peer can take of it is written where the server is.

**Its next step is a delivery**: stage 3.

## What is wrong today

- **A server's bound on time ends with the request's arrival.** `timeout` (`curios-prelude-build/std/http/Server.crs`) covers the request and nothing after it. Against a server whose `timeout` is two seconds, a peer that says nothing is answered 408 and closed on at 2.1 s; one that asks for 32 MiB and reads none still holds its connection at 20 s, 3.8 MB waiting unsent; and one that takes its reply and then sends a byte every half second still holds its own at 20 s, since `quiet` starts again at each piece. Under TLS the handshake stands before `timeout` begins: with the compiler built from `40193873b` and `Server/serve_tls` at the same two seconds, a peer that connects and says nothing, and one that sends the first three bytes of a greeting, are both still connected at 12 s, where one that finishes the handshake and then says nothing is closed on at 2.1 s. Other peers are answered at once meanwhile.
- **What a server states is how many connections and how large a message.** `Server` holds `connections`, `limits`, `timeout` and `quiet`, and `Limits` four lengths.

## How peers answer it

- **How long.** Every one bounds the request's head. For what follows there are three shapes: a bound on the whole, as Go's `ReadTimeout` and `WriteTimeout` and Node's `requestTimeout`; one between two pieces, as nginx's [`client_body_timeout` and `send_timeout`](https://nginx.org/en/docs/http/ngx_http_core_module.html), which a peer sending a byte at a time outlasts; and a least pace, as Apache's [`RequestReadTimeout`](https://httpd.apache.org/docs/mod/mod_reqtimeout.html) with `MinRate` and Kestrel's [`MinRequestBodyDataRate` and `MinResponseDataRate`](https://learn.microsoft.com/aspnet/core/fundamentals/servers/kestrel/options), which lets a slow peer finish and ends one that trickles. Apache bounds a TLS handshake by a stage of its own, `handshake=`, off unless set, since 2.4.39, and within the head's before it.

## The design

Settled by the user on 2026-12-22. Every figure below is a field of `http/Server` or an argument of a listener, so a program states its own; `Server/default` holds one of each to start from.

- **A peer is held to a pace.** A peer that has moved some octets since a phase began has had no longer than `timeout`, and `pace` more for each KiB of them. The phases are the request's arrival, the reply, and the reading after it; the handler's own time is in none. `timeout` is the field a server states today, and `pace` is a new one. `quiet` stays what closes early on a peer that has nothing more to send.
- **What has moved is counted, never what is to come.** A bound worked out from a length would let a peer that asks for 32 MiB and reads none of it hold its connection for the time the whole would take.
- **A phase is watched from beside it.** The connection is read and written through a stream that counts its octets and writes in pieces, and a branch beside the phase sleeps until the time the count allows, looks again, and ends the phase once that time has passed. It stands where `answer` calls `Io/timeout` today.
- **A TLS handshake is bounded by an argument of `Listener/serve_tls`**, since a server of any protocol has the same gap, and `http/Server` hands it its own `timeout`.
- **What `Server/default` states**: `timeout` as today, thirty seconds, and a `pace` of a second for each KiB, twice Apache's least pace and four times Kestrel's.

**Rejected.**

- **A bound on the whole**, which ends a slow reader of a large reply, and **one between two pieces**, which a peer sending an octet at a time outlasts.
- **A `timeout` and a `pace` for each phase**: a program that needs them apart asks for it, and the fields are split then.

## What it does not reach

A handler's own time, which a program bounds with `Io/timeout`. The work one request costs: the entry "A long decimal read into a number, or a large number written out, costs the square of its digits" stands for what a handler reads. A second request on a connection, which a server of `/std` does not read. A word to whoever runs the server when it is full, `/std` having nothing to say it with.

## Stages

3. **A peer holds a connection no longer than the server states.** The pace over the three phases, and the handshake's bound. **Check.** Each of the four peers above is closed on within its bound; a peer that reads its reply at the pace a server allows receives it whole; one that states a long content and sends none is answered 408 at `timeout`; and a handler slower than `timeout` is not ended.

## Verification and retirement

Verified by a clock a test hands the server for the bounds on time. Retired with `tcp/Listener` and `http/Server` documenting what each states, and `curios-prelude-build/README.md` holding why a pace counts what has moved.
