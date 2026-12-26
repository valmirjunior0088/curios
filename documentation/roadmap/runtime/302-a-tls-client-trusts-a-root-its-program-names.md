# A TLS client trusts a root its program names

**Not refined yet.** A program reaches a server over TLS only where a certificate authority of the set the compiler bundles vouches for it. So a server behind an authority of its own, a company's, a test's, one a developer made for a machine on a desk, cannot be reached, and the real host's client is checked against a public host alone. How a program names a root has no design, and none is drawn here: this waits on one, and on a consumer, a program that names such a server, of which the check of the real host is the first known. What follows is what the tree shows and what peers do, and no part of a design.

## What is missing today

- The real host builds one client configuration for the process from the anchors `webpki-roots` bundles (`CLIENT_CONFIG`, `curios-native/src/os_host.rs`), and `tls_start` takes a handle and a server name and nothing else, so `/std/tcp`'s `Socket/connect_tls` and `/std/http` above it have no way to name another root.
- The host's own suite completes a handshake over the loopback, under a client configuration the test builds and no program can (`curios-native/src/os_host/socket_tests.rs`). The one check that a program's client completes one is `cargo xtask conformance https` (`xtask/tasks/conformance/https.crs`), which asks `https://example.com/`: it needs the network and a host no one here runs, and the scripted host the suite's other tests run over performs no handshake. With a root a program names, a test serves TLS on the loopback under a certificate of its own, and the check needs neither.

## What peers do

- [Go](https://pkg.go.dev/crypto/tls#Config)'s `tls.Config` takes `RootCAs`, a pool a program fills, and uses the system's set where it is nil.
- [Node](https://nodejs.org/api/tls.html#tlscreatesecurecontextoptions)'s TLS options take `ca`, which replaces the bundled authorities for that connection; [curl](https://curl.se/docs/manpage.html#--cacert) takes `--cacert`; Python's [`SSLContext.load_verify_locations`](https://docs.python.org/3/library/ssl.html#ssl.SSLContext.load_verify_locations) adds to a context.

## Open

- Whether a named root adds to the bundled set or stands in its place, and for one connection or for the process.
- Where a program says it: an argument of `connect_tls`, a configuration token as `serve_tls` builds its own, or a value of `/std/http`'s request.
- What a page's host does with it, where the browser alone decides whom it trusts.

## Verification and retirement

Stated once a design says how a root is named. Its first consumer retires the step that asks a public host: the real host's client is then checked over the loopback, in the suite.
