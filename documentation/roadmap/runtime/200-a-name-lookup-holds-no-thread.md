# A name lookup holds no thread

**Not refined yet.** A lookup and a serial port's drain each hold a thread while somebody else decides when they end, a name server or a device, and one that is cut is left running, where [every other call answers its cut once it has ended](../../../curios-native/README.md#a-reply-that-comes-later-is-a-handle-the-host-files). So they have a limit, 64 between them, and that many stuck deny every later one. A server that looks up names its clients send meets it.

**Its next step is a design.** It waits on nothing.

**Known.** Where the system keeps a resolver behind a socket, a lookup is a wait on a stream and its cut the closing of it: asked so on 2026-12-27, `systemd-resolved` (`/run/systemd/resolve/io.systemd.Resolve`) answered in 1 to 4 ms, and macOS offers `DNSServiceGetAddrInfo` with a descriptor to wait on. A system without one, as many containers are, has `getaddrinfo` alone. Go writes the protocol itself for this reason and falls back to a thread for what it does not know, `.local` names among them.

**Not known.** What answers where there is no such service: a thread, waited for until the resolver gives up, or a resolver of our own, and what each loses. Whether a signal ends a drain on every driver, which `tcdrain`'s `EINTR` promises: it asks for a serial port.
