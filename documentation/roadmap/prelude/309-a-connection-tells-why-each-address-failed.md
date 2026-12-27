# A connection tells why each address failed

**Not refined yet.** A name may stand for several addresses, and a connection that none of them takes tells why the first failed and nothing of the others. The first is the right one for a program to decide by; the others are what whoever runs it may want to read. **It waits for a consumer**: a program whose user was misled by the first failure alone.

## What is missing

`connect_each` (`curios-prelude-build/std/tcp/Socket.crs`) tries each address in turn, and where none answers it waits for the first one's failure and answers that: what the later ones failed with is dropped where it is met (`| failure(_) => …`). `Io/Error` has no place for it, being one reason and one subject. Where the first address is one a firewall drops and the second is refused, the program says that the time ran out, and not that nothing listens there.

## Known

- **The first failure stays the answer**, as the user decided on 2026-12-26: the system lists last an address this machine has no route to, so the last failure is often about the machine and not about the server.
- **Peers keep the others beside it.** OkHttp raises the first failure with the rest attached to it. Node raises one error holding them all, whose own message is empty and whose code is copied from the first.
- **The cost is a list in every failure**, of a file as of a connection, that this one operation fills.

## Open

- Where the others stand: in every `Io/Error`; in an error of the connection's own, which `http/Client` and whoever connects would then name; or handed over as they happen, to whoever asks to be told of each attempt.
- What a reader is shown: each address with its reason, or only the reasons that differ from the first.

## What releases it, and what ends it

The program that was misled, with its two failures and what it printed. The specification is then refined, and retired once a connection that fails at two addresses for two reasons tells both, the first being still what a program matches on.
