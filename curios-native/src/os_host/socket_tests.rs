//! Sockets: a listener's address, a loopback connect, a TLS upgrade driven by the reads and writes that follow, and how each kind of end is reported.

use {
    super::test_support::*,
    super::*,
    crate::{GUEST_HEAP, guest_store, handle_ref, test_support::test_engine, worked},
    std::sync::mpsc,
    wasmtime::{AsContextMut, RootScope},
};

/// What every handle names is one [`OsResource`], so the enum's size is what a plain file or an unconnected socket costs to hold. The two TLS variants are boxed because a `rustls` connection carries its state inline, and unboxed it would set the size of every other kind.
///
/// The bound is the guard rather than the figure: unboxing either variant, or adding a third large one inline, puts a kilobyte back on every handle and fails here.
#[test]
fn a_resource_does_not_carry_a_tls_connection_inline() {
    assert!(
        size_of::<OsResource>() <= 64,
        "OsResource is {} bytes; the TLS connections are {} and {}",
        size_of::<OsResource>(),
        size_of::<ClientConnection>(),
        size_of::<ServerConnection>(),
    );
}

/// A listener's address is reusable, as the row promises, so a restart binds the port its predecessor's connections still linger on.
#[test]
fn a_listener_s_address_is_reusable() {
    let host = OsHost::with_args(vec![]);
    let (listener, _) = loopback_listener(&host);

    locked(&listener, |held| match &held.resource {
        Some(OsResource::Listener(socket)) => {
            assert!(socket.reuse_address().expect("the option read"));
        }
        _ => panic!("the listener is filed as one"),
    })
    .expect("the listener is filed");

    host.handle_close(listener);
}

/// A connection sends each write as it is made, the one a program opened and the one a listener accepted alike.
#[test]
fn both_ends_of_a_connection_send_at_once() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    for end in [&client, &server] {
        locked(end, |held| match &held.resource {
            Some(OsResource::Connected(socket)) => {
                assert!(socket.tcp_nodelay().expect("the option read"));
            }
            _ => panic!("the end is filed as connected"),
        })
        .expect("the end is filed");
    }

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A listener that cannot be made is the row's failure, whichever step refused it: an address a listener already holds refuses the bind, and the failure says so.
#[test]
fn a_listener_at_a_held_address_is_refused() {
    let host = OsHost::with_args(vec![]);
    let (listener, blob) = loopback_listener(&host);

    assert_eq!(host.socket_listen(blob.into()), Err(Failure::AddressInUse));

    host.handle_close(listener);
}

/// A listener at an address no interface of this machine has is refused as that, an IPv4 and an IPv6 one alike, whether or not this machine speaks IPv6. Both addresses are of the ranges kept for documentation, which no machine is given.
#[test]
fn a_listener_at_another_machines_address_is_refused_as_that() {
    let host = OsHost::with_args(vec![]);

    for address in [&b"192.0.2.1:0"[..], b"[2001:db8::1]:0"] {
        assert_eq!(
            host.socket_listen(address.into()),
            Err(Failure::AddressNotHere)
        );
    }
}

/// A listener never blocks: `socket_accept` with nothing pending answers `WouldBlock`. A connect to it answers at once on loopback or goes pending and settles through a watch and `socket_finish_connect`, which is idempotent on a settled socket. Both ends are non-blocking, so a read before any write answers `WouldBlock` and one after a watch is ready serves the bytes.
#[test]
fn a_loopback_connect_settles_and_both_ends_would_block_before_data() {
    let host = OsHost::with_args(vec![]);
    let (listener, blob) = loopback_listener(&host);
    assert!(matches!(
        host.socket_accept(listener.clone()),
        Err(Failure::WouldBlock)
    ));

    let client = host.socket_open(blob.clone().into()).unwrap();
    match host.socket_connect(client.clone(), blob.into()) {
        Ok(()) => {}
        Err(Failure::WouldBlock) => {
            assert!(awaited(&host, &client, false, true));
            assert_eq!(host.socket_finish_connect(client.clone()), Ok(()));
        }
        Err(failure) => panic!("connect answered {failure:?}"),
    }
    assert_eq!(host.socket_finish_connect(client.clone()), Ok(()));

    assert!(awaited(&host, &listener, true, false));
    let server = host.socket_accept(listener.clone()).unwrap();

    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"ping"))
            .come(&host),
        Ok(())
    );
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"ping")))
    );

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A listener scripted to answer that a connection was lost in its queue, or that a signal interrupted the call, and then a connection, answers the connection. One scripted to answer a failure of its own after them answers that, and is asked no further.
#[test]
fn an_accept_passes_over_a_connection_lost_in_the_queue() {
    let scripted = |errors: &[rustix::io::Errno]| {
        let mut answers = errors
            .iter()
            .map(|errno| Err(std::io::Error::from(*errno)))
            .chain([Ok("a connection")]);

        next_connection(|| answers.next().expect("the listener is asked no further"))
    };
    let passed = [LOST_IN_THE_QUEUE, &[rustix::io::Errno::INTR]].concat();

    assert_eq!(scripted(&passed).ok(), Some("a connection"));
    for own in [
        rustix::io::Errno::AGAIN,
        rustix::io::Errno::MFILE,
        rustix::io::Errno::NFILE,
        rustix::io::Errno::INVAL,
        rustix::io::Errno::PERM,
    ] {
        let failed = scripted(&[&passed[..], &[own]].concat()).expect_err("the listener failed");
        assert_eq!(failed.raw_os_error(), Some(own.raw_os_error()));
    }
}

/// A TLS upgrade files the stream and touches the socket not at all: the client hello leaves only when the guest first writes, which takes its bytes and answers `WouldBlock` for what it holds of them while the reply is awaited, as a flush does meanwhile, and the bytes the server side then reads are a TLS handshake record — the handshake is driven by the guest's own reads and writes and parks like any other progress. A plaintext reply is not TLS, so the client's next read reports `TlsError`, and so does the one after it, the handle being held until it is closed.
#[test]
fn a_tls_upgrade_is_driven_by_the_reads_and_writes_that_follow() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"localhost")),
        Ok(())
    );
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"x"))
            .come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(host.handle_flush(client.clone()), Err(Failure::WouldBlock));

    assert!(awaited(&host, &server, true, false));
    let hello = host
        .handle_read(server.clone(), 4096)
        .come(&host)
        .unwrap()
        .expect("the client hello");
    assert_eq!(&hello[..2], &[0x16, 0x03], "a TLS handshake record");

    assert!(
        host.handle_write(
            server.clone(),
            Box::from(*b"HTTP/1.0 400 Bad Request\r\n\r\n")
        )
        .come(&host)
        .is_ok()
    );
    assert!(awaited(&host, &client, true, false));
    assert_eq!(
        host.handle_read(client.clone(), 8).come(&host),
        Err(Failure::TlsError)
    );
    assert_eq!(
        host.handle_read(client.clone(), 8).come(&host),
        Err(Failure::TlsError)
    );

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A TLS write is held until the handshake is over, however much of it has come: a peer's record begun and not ended leaves the write waiting, never told as sent.
#[test]
fn a_tls_write_is_held_until_the_handshake_is_over() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"localhost")),
        Ok(())
    );
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"x"))
            .come(&host),
        Err(Failure::WouldBlock)
    );

    // Four of the five bytes a record's header is.
    assert_eq!(
        host.handle_write(server.clone(), Box::from([0x16, 0x03, 0x03, 0x00]))
            .come(&host),
        Ok(())
    );
    assert!(awaited(&host, &client, true, false));
    assert_eq!(host.handle_flush(client.clone()), Err(Failure::WouldBlock));

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A loopback pair upgraded at both ends, stopped halfway through its handshake: the client's hello is answered and its `hello` held behind the rest, so the client's next flush sends the end of the handshake and that word together. Beside the listener and the server's configuration, to close.
fn half_shaken(host: &OsHost) -> (Handle, Handle, [Handle; 2]) {
    let (listener, client, server) = loopback_pair(host);
    let config = host
        .tls_server_config(CURRENT.into(), TEST_KEY.into())
        .expect("the certificate is of the key");
    assert_eq!(
        host.tls_start_server(server.clone(), config.clone()),
        Ok(())
    );
    assert_eq!(trusting("localhost")(host, client.clone()), Ok(()));

    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"hello"))
            .come(host),
        Err(Failure::WouldBlock)
    );
    assert!(awaited(host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(host),
        Err(Failure::WouldBlock)
    );
    assert!(awaited(host, &client, true, false));

    (client, server, [listener, config])
}

/// A reader waiting on a TLS stream is told of what a write took in for it with the end of the handshake, whose bytes are no longer in the socket.
#[test]
fn a_reader_is_told_of_what_a_tls_write_took_in_with_the_handshake() {
    let host = OsHost::with_args(vec![]);
    let (client, server, others) = half_shaken(&host);

    // The word is a push of its own, which the kernel keeps until the end of the handshake is acknowledged, and so sends once the server has read that: sent as it comes, it is there to be read with it.
    locked(&client, |held| match &held.resource {
        Some(OsResource::ClientTls { socket, .. }) => socket.set_tcp_nodelay(true),
        _ => panic!("the client is a TLS stream"),
    })
    .expect("the client is filed")
    .expect("its socket takes the option");
    assert_eq!(host.handle_flush(client.clone()), Ok(()));
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_write(server.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"hello")))
    );

    for handle in [client, server].into_iter().chain(others) {
        host.handle_close(handle);
    }
}

/// And of what one took in long after it: a write the socket takes nothing of reads what the peer sent meanwhile. The peer here reads none of what fills the two sockets between them.
#[test]
fn a_reader_is_told_of_what_a_blocked_tls_write_took_in() {
    let host = OsHost::with_args(vec![]);
    let (client, server, others) = half_shaken(&host);

    assert_eq!(host.handle_flush(client.clone()), Ok(()));
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"hello")))
    );
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );

    assert_eq!(
        host.handle_write(server.clone(), vec![0; 1 << 25].into())
            .come(&host),
        Err(Failure::WouldBlock)
    );
    while watched(&host, &server, false, true) {
        assert_eq!(host.handle_flush(server.clone()), Err(Failure::WouldBlock));
    }
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"more"))
            .come(&host),
        Ok(())
    );
    assert!(awaited(&host, &server, true, false));
    assert_eq!(host.handle_flush(server.clone()), Err(Failure::WouldBlock));
    assert!(watched(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"more")))
    );

    for handle in [client, server].into_iter().chain(others) {
        host.handle_close(handle);
    }
}

/// And of a failure one met: the write that refuses the peer's certificate has read it, and the read that waits is told the same reason.
#[test]
fn a_reader_is_told_of_a_failure_a_tls_write_met() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);
    let config = host
        .tls_server_config(CURRENT.into(), TEST_KEY.into())
        .expect("the certificate is of the key");
    assert_eq!(
        host.tls_start_server(server.clone(), config.clone()),
        Ok(())
    );
    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"localhost")),
        Ok(())
    );

    assert_eq!(
        host.handle_read(client.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert!(awaited(&host, &client, true, false));
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"x"))
            .come(&host),
        Err(Failure::CertificateUntrusted)
    );
    assert!(watched(&host, &client, true, false));
    assert_eq!(
        host.handle_read(client.clone(), 8).come(&host),
        Err(Failure::CertificateUntrusted)
    );

    for handle in [client, server, config, listener] {
        host.handle_close(handle);
    }
}

/// And a writer is told of the failure where the host still holds what the socket takes nothing of: its flush comes to the failure then, so it is woken into it. The peer here reads none of what fills the two sockets between them.
#[test]
fn a_writer_is_told_of_a_failure_its_blocked_tls_stream_met() {
    let host = OsHost::with_args(vec![]);
    let (client, server, others) = half_shaken(&host);

    assert_eq!(host.handle_flush(client.clone()), Ok(()));
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"hello")))
    );
    assert_eq!(
        host.handle_write(server.clone(), vec![0; 1 << 25].into())
            .come(&host),
        Err(Failure::WouldBlock)
    );
    while watched(&host, &server, false, true) {
        assert_eq!(host.handle_flush(server.clone()), Err(Failure::WouldBlock));
    }

    locked(&server, |held| {
        let Some(OsResource::ServerTls { conn, .. }) = &mut held.resource else {
            panic!("the server is a TLS stream");
        };
        conn.read_tls(&mut &[0x17, 0x03, 0x03, 0x00, 0x01, 0x00][..])
            .expect("the stream takes the record");
        assert!(conn.process_new_packets().is_err());
    })
    .expect("the server is filed");
    assert!(watched(&host, &server, false, true));
    assert_eq!(host.handle_flush(server.clone()), Err(Failure::TlsError));

    for handle in [client, server].into_iter().chain(others) {
        host.handle_close(handle);
    }
}

/// A writer whose writes the host holds none of waits for the socket of a stream that failed while records are still to be pushed: its flush pushes those and never comes to the failure, so told of it, it would flush, block and be woken again for as long as the socket takes nothing. One whose writes the host still holds is told, and so is a reader. The record that fails the stream is one nothing seals.
#[test]
fn a_writer_waits_for_the_socket_of_a_tls_stream_that_failed() {
    let host = OsHost::with_args(vec![]);
    let (client, server, others) = half_shaken(&host);

    assert_eq!(host.handle_flush(client.clone()), Ok(()));
    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"hello")))
    );

    let asked = locked(&server, |held| {
        let Some(OsResource::ServerTls { conn, .. }) = &mut held.resource else {
            panic!("the server is a TLS stream");
        };
        conn.writer()
            .write_all(b"words")
            .expect("the stream takes the words");
        conn.read_tls(&mut &[0x17, 0x03, 0x03, 0x00, 0x01, 0x00][..])
            .expect("the stream takes the record");
        assert!(conn.process_new_packets().is_err());
        assert!(conn.wants_write());

        [
            (PollFlags::OUT, false),
            (PollFlags::OUT, true),
            (PollFlags::IN, false),
        ]
        .map(|(asked, holds)| tls_watch(conn, asked, holds))
    })
    .expect("the server is filed");
    assert_eq!(asked, [Some(PollFlags::OUT), None, None]);

    for handle in [client, server].into_iter().chain(others) {
        host.handle_close(handle);
    }
}

/// A TLS stream whose peer ends its side with no closure alert has been cut, not ended: its read reports `TlsError` where a plain socket's reads the end of the stream, so what arrived is not taken for the whole of it. The peer here ends its sending half before the handshake has begun, which `rustls` reports as it does an end after it.
#[test]
fn a_tls_stream_ended_without_its_alert_reads_as_a_failure() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"localhost")),
        Ok(())
    );
    assert_eq!(host.handle_finish(server.clone()).come(&host), Ok(()));

    // Driven as a program drives it: with the client hello still unsent, a watch to read wakes on the socket's writability as well, so a read can come before the peer's end has arrived and answer `WouldBlock`, and the program waits again.
    let read = loop {
        assert!(awaited(&host, &client, true, false));

        match host.handle_read(client.clone(), 8).come(&host) {
            Err(Failure::WouldBlock) => continue,
            read => break read,
        }
    };
    assert_eq!(read, Err(Failure::TlsError));

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// The key every certificate below is of: public here, and trusted by nothing but these tests.
const TEST_KEY: &[u8] = b"-----BEGIN PRIVATE KEY-----
MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgOca1nU2MLFZvIV56
d0szIoDy7XmwLJLYX0bJIUAg2KOhRANCAAT0bT/czmBIpeZsQ4JKMU6/DKhMM+h/
rMO1S9ZMvLHgrkfM1o6JpHKInzrv90xsQNmbFng79BECYNvmCyKf2TH/
-----END PRIVATE KEY-----
";

/// A certificate for `localhost` that nothing but itself vouches for, good until the year 9999.
const CURRENT: &[u8] = b"-----BEGIN CERTIFICATE-----
MIIBVTCB/KADAgECAhQtVa9tEpMq2VFY10bBh/cVaK3PVTAKBggqhkjOPQQDAjAW
MRQwEgYDVQQDDAtjdXJpb3MgdGVzdDAgFw0wMDAxMDEwMDAwMDBaGA85OTk5MTIz
MTIzNTk1OVowFjEUMBIGA1UEAwwLY3VyaW9zIHRlc3QwWTATBgcqhkjOPQIBBggq
hkjOPQMBBwNCAAT0bT/czmBIpeZsQ4JKMU6/DKhMM+h/rMO1S9ZMvLHgrkfM1o6J
pHKInzrv90xsQNmbFng79BECYNvmCyKf2TH/oyYwJDAUBgNVHREEDTALgglsb2Nh
bGhvc3QwDAYDVR0TAQH/BAIwADAKBggqhkjOPQQDAgNIADBFAiEA+CODkZ5ZW9q+
6N3N0UQUBhLsfeUbv7GiYux8QxP0/oECIGC2FRQ0xUzA3qHZPnU5XJ1vhU6Yu7Ch
h7Gj+dWO/eDR
-----END CERTIFICATE-----
";

/// [`CURRENT`], but over since the first day of 2001.
const OVER: &[u8] = b"-----BEGIN CERTIFICATE-----
MIIBVDCB+qADAgECAhRrVG6kF/wM+24ExpkpXZefN/T/4zAKBggqhkjOPQQDAjAW
MRQwEgYDVQQDDAtjdXJpb3MgdGVzdDAeFw0wMDAxMDEwMDAwMDBaFw0wMTAxMDEw
MDAwMDBaMBYxFDASBgNVBAMMC2N1cmlvcyB0ZXN0MFkwEwYHKoZIzj0CAQYIKoZI
zj0DAQcDQgAE9G0/3M5gSKXmbEOCSjFOvwyoTDPof6zDtUvWTLyx4K5HzNaOiaRy
iJ867/dMbEDZmxZ4O/QRAmDb5gsin9kx/6MmMCQwFAYDVR0RBA0wC4IJbG9jYWxo
b3N0MAwGA1UdEwEB/wQCMAAwCgYIKoZIzj0EAwIDSQAwRgIhAPCVh0zagVC06sKx
L2nohvpky5TPzCHKVUUNlXInIV+NAiEAonuNBlTp4bB9JdSvBFpiUdxEAf30FFtf
sUhNAd9S268=
-----END CERTIFICATE-----
";

/// [`CURRENT`], but marked as an authority's, as `openssl req -x509` marks one unless told not to.
const AUTHORITY: &[u8] = b"-----BEGIN CERTIFICATE-----
MIIBWTCB/6ADAgECAhR+5sUtXhOFETVksW0IsP15fzBh4TAKBggqhkjOPQQDAjAW
MRQwEgYDVQQDDAtjdXJpb3MgdGVzdDAgFw0wMDAxMDEwMDAwMDBaGA85OTk5MTIz
MTIzNTk1OVowFjEUMBIGA1UEAwwLY3VyaW9zIHRlc3QwWTATBgcqhkjOPQIBBggq
hkjOPQMBBwNCAAT0bT/czmBIpeZsQ4JKMU6/DKhMM+h/rMO1S9ZMvLHgrkfM1o6J
pHKInzrv90xsQNmbFng79BECYNvmCyKf2TH/oykwJzAUBgNVHREEDTALgglsb2Nh
bGhvc3QwDwYDVR0TAQH/BAUwAwEB/zAKBggqhkjOPQQDAgNJADBGAiEAk8QuFMbN
LGTZ8ca/Z/8Y8rfLzsuscLgnEwmsPp7X8wMCIQD9lQLyrHdZBbnBt4dmrWeQvii+
+OrQvMNPSd5wJLvSyg==
-----END CERTIFICATE-----
";

/// An upgrade to a client of the server `name` that trusts [`CURRENT`] and nothing else.
fn trusting(name: &'static str) -> impl FnOnce(&OsHost, Handle) -> Result<(), Failure> {
    move |_, client| {
        let mut roots = RootCertStore::empty();
        for certificate in rustls_pemfile::certs(&mut &CURRENT[..]) {
            roots
                .add(certificate.expect("a certificate"))
                .expect("an anchor");
        }

        start_client_tls(
            &client,
            client_config(roots),
            ServerName::try_from(name).expect("a server's name"),
        )
    }
}

/// What a client upgraded as `upgrade` upgrades it reads to its end of a peer that serves `certificate`, says `hello` and ends its side, reading nothing itself, the client's own side ended before it reads anything where `finished`: both ends driven by one loop, as a program drives two connections.
fn read_of_a_peer(
    certificate: &[u8],
    finished: bool,
    upgrade: impl FnOnce(&OsHost, Handle) -> Result<(), Failure>,
) -> Result<Vec<u8>, Failure> {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);
    let config = host
        .tls_server_config(certificate.into(), TEST_KEY.into())
        .expect("the certificate is of the key");
    assert_eq!(
        host.tls_start_server(server.clone(), config.clone()),
        Ok(())
    );
    assert_eq!(upgrade(&host, client.clone()), Ok(()));

    // The host takes the peer's line at once, and hands it on and ends the peer's side as the handshake lets it.
    let mut said = host
        .handle_write(server.clone(), Box::from(*b"hello"))
        .come(&host);
    let mut told = match finished {
        true => host.handle_finish(client.clone()).come(&host),
        false => Ok(()),
    };
    let mut bytes = Vec::new();
    let read = loop {
        match host.handle_read(client.clone(), 8).come(&host) {
            Ok(Some(chunk)) => {
                bytes.extend(chunk);
                continue;
            }
            Ok(None) => break Ok(bytes),
            Err(Failure::WouldBlock) => {}
            Err(failure) => break Err(failure),
        }

        let telling = told == Err(Failure::WouldBlock);
        let mut watches = vec![host.handle_watch(client.clone(), true, telling)];
        if said == Err(Failure::WouldBlock) {
            watches.push(host.handle_watch(server.clone(), false, true));
        }
        assert!(any_awaited(&host, watches));
        if said == Err(Failure::WouldBlock) {
            said = host.handle_finish(server.clone()).come(&host);
        }
        if telling {
            told = host.handle_finish(client.clone()).come(&host);
        }
    };

    for handle in [server, client, config, listener] {
        host.handle_close(handle);
    }

    read
}

/// A certificate is refused for what is wrong with it: its dates are looked at first, then who vouches for it, and the name it is for last. The host's own client trusts the bundled authorities alone, which vouch for none of these, so the name is reached by a client that trusts the certificate itself, and that client reads its peer where the name is right.
#[test]
fn a_certificate_is_refused_for_what_is_wrong_with_it() {
    let bundled = |host: &OsHost, client: Handle| host.tls_start(client, Box::from(*b"localhost"));

    assert_eq!(
        read_of_a_peer(OVER, false, bundled),
        Err(Failure::CertificateNotCurrent)
    );
    assert_eq!(
        read_of_a_peer(CURRENT, false, bundled),
        Err(Failure::CertificateUntrusted)
    );
    assert_eq!(
        read_of_a_peer(AUTHORITY, false, bundled),
        Err(Failure::CertificateUntrusted)
    );
    assert_eq!(
        read_of_a_peer(CURRENT, false, trusting("elsewhere.example")),
        Err(Failure::CertificateForAnother)
    );
    assert_eq!(
        read_of_a_peer(CURRENT, false, trusting("localhost")),
        Ok(b"hello".to_vec())
    );
}

/// A certificate whose time has not come is refused as one whose time is over is, and one refused for a reason no failure names is the secure channel's failure.
#[test]
fn a_certificate_refused_otherwise_is_no_reason_of_its_own() {
    for (why, failure) in [
        (
            CertificateError::NotValidYet,
            Failure::CertificateNotCurrent,
        ),
        (CertificateError::Revoked, Failure::TlsError),
        (CertificateError::BadSignature, Failure::TlsError),
    ] {
        let error = std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            rustls::Error::InvalidCertificate(why),
        );

        assert_eq!(tls_failure(error), failure);
    }
}

/// A connect nobody listens for is refused — at once, or through `socket_finish_connect` once the pending connect has settled — and the socket is gone either way.
#[test]
fn a_refused_connect_reports_and_drops_the_socket() {
    let host = OsHost::with_args(vec![]);

    // A port the kernel just handed out and nothing holds: the connect meets an RST wherever the platform sends one. A bound socket that never listens is not the same staging — Linux refuses a connect to one, macOS leaves the SYN unanswered — so the port is taken to learn its number and released before the connect.
    let holder = Socket::new(Domain::IPV4, Type::STREAM, None).expect("a socket");
    holder
        .bind(&SockAddr::from(
            "127.0.0.1:0"
                .parse::<std::net::SocketAddr>()
                .expect("an address"),
        ))
        .expect("a loopback port");
    let port = holder
        .local_addr()
        .expect("a bound address")
        .as_socket()
        .expect("an IP address")
        .port();
    drop(holder);
    let blob = format!("127.0.0.1:{port}").into_bytes();

    let client = host.socket_open(blob.clone().into()).unwrap();
    let outcome = match host.socket_connect(client.clone(), blob.into()) {
        Err(Failure::WouldBlock) => {
            // A settled connect is reported as the platform reports it: Linux answers a refused one ready to write, macOS hung up, and the failure rides either. A watch is ready on any of the three for the same reason — a handle in one of those states will never become ready.
            assert!(awaited(&host, &client, false, true));
            host.socket_finish_connect(client.clone())
        }
        other => other,
    };
    assert_eq!(outcome, Err(Failure::ConnectionRefused));
    assert_eq!(
        host.handle_read(client, 8).come(&host),
        Err(Failure::Closed)
    );
}

/// A socket connected to itself found nobody listening, and says so: the system may make a connect from the port it is made to, as this one is by binding it there first, at that address or at none, and the two openings meet, or, on macOS, the connect is refused as no valid one. The port is free at once for the server that is to listen there.
#[test]
fn a_connect_that_reaches_itself_is_refused() {
    refused_from(std::net::Ipv4Addr::LOCALHOST);
    refused_from(std::net::Ipv4Addr::UNSPECIFIED);
}

/// Hold a connect over the loopback, from a socket bound at `address`, to its own port, to being refused.
fn refused_from(address: std::net::Ipv4Addr) {
    let host = OsHost::with_args(vec![]);
    let client = host.socket_open(Box::from(*b"127.0.0.1:0")).unwrap();
    let here = locked(&client, |held| match &held.resource {
        Some(OsResource::Unconnected(socket)) => {
            let any = std::net::SocketAddr::from((address, 0));
            socket.bind(&SockAddr::from(any)).expect("a port");
            socket
                .local_addr()
                .expect("a bound address")
                .as_socket()
                .expect("an IP address")
        }
        _ => panic!("the socket is filed as unconnected"),
    })
    .expect("the socket is filed");

    let blob = format!("127.0.0.1:{}", here.port()).into_bytes();
    let outcome = match host.socket_connect(client.clone(), blob.clone().into()) {
        Err(Failure::WouldBlock) => {
            assert!(awaited(&host, &client, false, true));
            host.socket_finish_connect(client.clone())
        }
        other => other,
    };

    assert_eq!(outcome, Err(Failure::ConnectionRefused));
    assert_eq!(
        host.handle_read(client, 8).come(&host),
        Err(Failure::Closed)
    );
    let listener = host.socket_listen(blob.into());
    host.handle_close(listener.expect("the port is free"));
}

/// A flush pushes what `rustls` holds: after a TLS upgrade and before any write, the client's hello waits inside `rustls`, and flushing is what puts it on the wire. A standard stream holds nothing here, and a kind no write reaches, as a listener, and an unknown handle are `NotFound`.
#[test]
fn a_flush_pushes_what_rustls_holds() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(host.handle_flush(Handle::Stdout), Ok(()));
    assert_eq!(
        host.handle_flush(Handle::Held(Arc::new(()))),
        Err(Failure::NotFound)
    );
    assert_eq!(host.handle_flush(listener.clone()), Err(Failure::NotFound));

    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"localhost")),
        Ok(())
    );
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Err(Failure::WouldBlock)
    );
    assert_eq!(host.handle_flush(client.clone()), Ok(()));

    assert!(awaited(&host, &server, true, false));
    let hello = host
        .handle_read(server.clone(), 4096)
        .come(&host)
        .unwrap()
        .unwrap();
    assert_eq!(&hello[..2], &[0x16, 0x03], "a TLS handshake record");

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// Everything `handle` sends until its stream ends, each read waited for through a watch.
fn read_to_the_end(host: &OsHost, handle: &Handle) -> Vec<u8> {
    let mut bytes = Vec::new();

    loop {
        assert!(awaited(host, handle, true, false));

        match host.handle_read(handle.clone(), 4096).come(host) {
            Ok(Some(chunk)) => bytes.extend(chunk),
            Ok(None) => return bytes,
            Err(Failure::WouldBlock) => {}
            Err(failure) => panic!("the read answered {failure:?}"),
        }
    }
}

/// A finish ends the sending half alone: the peer reads the end of the stream, and what the peer sends afterwards is still read. A kind with no sending half of its own — standard input, a listener — and an unknown handle are `NotFound`.
#[test]
fn a_finished_socket_ends_for_its_peer_and_still_reads() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.handle_finish(Handle::Stdin).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.handle_finish(listener.clone()).come(&host),
        Err(Failure::NotFound)
    );
    assert_eq!(
        host.handle_finish(Handle::Held(Arc::new(()))).come(&host),
        Err(Failure::NotFound)
    );

    assert_eq!(
        host.handle_write(server.clone(), Box::from(*b"done"))
            .come(&host),
        Ok(())
    );
    assert_eq!(host.handle_finish(server.clone()).come(&host), Ok(()));
    assert_eq!(read_to_the_end(&host, &client), b"done");

    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"late"))
            .come(&host),
        Ok(())
    );
    host.handle_close(client);
    assert_eq!(read_to_the_end(&host, &server), b"late");

    host.handle_close(server);
    host.handle_close(listener);
}

/// A finish of a connection its peer has reset says that nobody reads it, as a write there does, and not the system's number for a socket that is not connected.
#[test]
fn a_finish_after_a_reset_says_that_the_reader_has_gone() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    // One told to linger for no time resets its connection as it closes, on every system.
    locked(&client, |held| match &held.resource {
        Some(OsResource::Connected(socket)) => socket.set_linger(Some(std::time::Duration::ZERO)),
        _ => panic!("the client is filed as connected"),
    })
    .expect("the client is filed")
    .expect("the option set");
    host.handle_close(client);
    assert!(awaited(&host, &server, true, false));

    assert_eq!(
        host.handle_finish(server.clone()).come(&host),
        Err(Failure::BrokenPipe)
    );

    host.handle_close(server);
    host.handle_close(listener);
}

/// A TLS stream's finish ends its sending half alone, its closure alert ahead of the end: a client that finishes before its handshake is over still makes it, and reads its peer to the end the peer's own alert tells, where an end without one is the failure of a stream cut short.
#[test]
fn a_finished_tls_stream_still_reads_its_peer_to_the_end() {
    assert_eq!(
        read_of_a_peer(CURRENT, true, trusting("localhost")),
        Ok(b"hello".to_vec())
    );
}

/// A lookup is refused before it starts for a host that is not UTF-8, which names nothing a resolver could find, one that holds a NUL, or a port past the sixteen bits a port is.
#[test]
fn a_lookup_of_no_host_or_no_port_is_refused_before_it_starts() {
    const EINVAL: u32 = 22;

    let host = OsHost::with_args(vec![]);

    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"\xffhost"), 80)),
        Err(Failure::NotFound)
    );
    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"local\0host"), 80)),
        Err(Failure::ZeroByte)
    );
    assert_eq!(
        come(&host, host.dns_lookup(Box::from(*b"localhost"), 65_536)),
        Err(Failure::Other(EINVAL))
    );
}

/// A lookup the resolver could not finish is no name that names nothing: a resolver that could not be reached or gave up answers `LookupFailed`, a lookup asked for wrongly `Unnumbered`, a failure of the system what its errno is, and only no such name, or no address for it, `NotFound`.
#[test]
fn a_lookup_to_try_again_is_told_from_a_name_that_names_nothing() {
    let unread = || std::io::Error::other("failed to lookup address information");
    let exhausted = std::io::Error::from(rustix::io::Errno::MFILE);

    assert_eq!(
        lookup_failure(LookupErrorKind::Again, unread()),
        Failure::LookupFailed
    );
    assert_eq!(
        lookup_failure(LookupErrorKind::Fail, unread()),
        Failure::LookupFailed
    );
    assert_eq!(
        lookup_failure(LookupErrorKind::Family, unread()),
        Failure::Unnumbered
    );
    assert_eq!(
        lookup_failure(LookupErrorKind::NoName, unread()),
        Failure::NotFound
    );
    assert_eq!(
        lookup_failure(LookupErrorKind::NoData, unread()),
        Failure::NotFound
    );
    assert_eq!(
        lookup_failure(LookupErrorKind::System, exhausted),
        Failure::TooManyFiles
    );
}

/// An upgrade that cannot start leaves the socket as it was: connected, and still serving plaintext.
#[test]
fn a_tls_upgrade_that_cannot_start_leaves_the_socket_connected() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);

    assert_eq!(
        host.tls_start(client.clone(), Box::from(*b"\xff")),
        Err(Failure::TlsError)
    );
    assert_eq!(
        host.handle_write(client.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );

    assert!(awaited(&host, &server, true, false));
    assert_eq!(
        host.handle_read(server.clone(), 8).come(&host),
        Ok(Some(Box::from(*b"x")))
    );

    host.handle_close(server);
    host.handle_close(client);
    host.handle_close(listener);
}

/// A wait's list may hold a watch twice, two watches of one handle, and the handle beside them, before and after, a TLS stream's as any other's: each is looked at and let go of before the next, so the list is reported on, and a wait on it ends once a watch is ready.
#[test]
fn a_wait_ends_on_a_watch_listed_twice_and_beside_its_target() {
    for tls in [false, true] {
        let host = Arc::new(OsHost::with_args(vec![]));
        let (listener, client, server) = loopback_pair(&host);
        if tls {
            assert_eq!(
                host.tls_start(client.clone(), Box::from(*b"localhost")),
                Ok(())
            );
        }
        let watch = host.handle_watch(client.clone(), true, false);
        let other = host.handle_watch(client.clone(), true, false);

        // A handshake yet to start asks to write, which its socket takes at once; a plain socket's watch waits for what its peer sends. A handle that is no wait is ready.
        let before = match tls {
            true => vec![0, 1, 2, 3, 4],
            false => vec![0, 4],
        };
        let listed = vec![
            client.clone(),
            watch.clone(),
            watch.clone(),
            other.clone(),
            client.clone(),
        ];
        assert_eq!(
            in_time(&host, move |host| host.handle_ready(listed)),
            before,
            "over TLS: {tls}"
        );

        // Watches alone, so that the wait polls.
        assert_eq!(
            host.handle_write(server.clone(), Box::from(*b"x"))
                .come(&host),
            Ok(())
        );
        let listed = vec![watch.clone(), watch.clone(), other.clone()];
        assert!(in_time(&host, move |host| host.wait(listed)).is_ok());

        for handle in [watch, other, server, client, listener] {
            host.handle_close(handle);
        }
    }
}

/// A reply to come is one handle however often a wait lists it: it is polled once woken, and the wait on it ends.
#[test]
fn a_wait_ends_on_a_reply_to_come_listed_twice() {
    let host = Arc::new(OsHost::with_args(vec![]));
    let (signal, signalled) = mpsc::channel::<()>();
    let work = worked(move || {
        signalled.recv().unwrap();

        3u64
    });
    let Err(token) = host.later(work.erased()) else {
        panic!("the work waits for its signal");
    };

    let listed = vec![token.clone(), token.clone()];
    assert!(in_time(&host, move |host| host.handle_ready(listed)).is_empty());

    signal.send(()).unwrap();
    let listed = vec![token.clone(), token.clone()];
    assert!(in_time(&host, move |host| host.wait(listed)).is_ok());
    assert_eq!(read::<Result<u64, Failure>>(&host, &token).unwrap(), 3);
}

/// A connection the program let go of unclosed stays open until a collection finds it unreached, and its peer then reads its end.
#[test]
fn a_connection_let_go_of_unclosed_ends_for_its_peer_at_a_collection() {
    let engine = test_engine();
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);
    let mut store = guest_store(engine, GUEST_HEAP);

    {
        let mut reached = RootScope::new(&mut store);
        handle_ref(&mut reached, client).unwrap();
        reached.as_context_mut().gc(None).unwrap();
        assert_eq!(
            host.handle_read(server.clone(), 8).come(&host),
            Err(Failure::WouldBlock)
        );
    }
    store.gc(None).unwrap();

    assert!(awaited(&host, &server, true, false));
    assert_eq!(host.handle_read(server.clone(), 8).come(&host), Ok(None));

    host.handle_close(server);
    host.handle_close(listener);
}

/// A watch keeps what it watches: with no other reference to the connection left, it is still not ready until its peer sends, where a closed one's watch is ready at once.
#[test]
fn a_watch_keeps_the_handle_it_watches() {
    let host = OsHost::with_args(vec![]);
    let (listener, client, server) = loopback_pair(&host);
    let watch = host.handle_watch(client, true, false);

    assert!(host.handle_ready(vec![watch.clone()]).is_empty());
    assert_eq!(
        host.handle_write(server.clone(), Box::from(*b"x"))
            .come(&host),
        Ok(())
    );
    let now = host.clock_mono().unwrap();
    let deadline = host.clock_deadline(now.secs + 5, now.nanos);
    host.wait(vec![watch.clone(), deadline]).unwrap();
    assert_eq!(host.handle_ready(vec![watch.clone()]), [0]);

    for handle in [watch, server, listener] {
        host.handle_close(handle);
    }
}
