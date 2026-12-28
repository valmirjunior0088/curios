//! A program that can suspend, run to its end: its turns advanced one after another, and the host's wait between them.
//!
//! The entry answers the first turn and [`ADVANCE`] every later one, each turn the five values [`ADVANCE`] states. What crosses from one turn to the next — the rest, and the cancel an exit runs — is held as an owned root, and everything else a turn hands back is read inside a root scope of its own, so a run of any length holds what its present suspension needs and nothing it has finished with.

use {
    super::{ExitTrap, Guest},
    crate::{handle_of, raised, raised_defect},
    curios_abi::{ADVANCE, DEADLOCK, Handle, HostOps, Waited},
    wasmtime::{
        AnyRef, AsContextMut, Func, Instance, OwnedRooted, RootScope, Rooted, Store, TypedFunc,
    },
};

/// One turn as the program answers it.
type Turn = (
    i32,
    Option<Rooted<AnyRef>>,
    Option<Rooted<AnyRef>>,
    Option<Rooted<AnyRef>>,
    Option<Rooted<AnyRef>>,
);

/// The advance, taking the description it forces.
type Advance = TypedFunc<Option<Rooted<AnyRef>>, Turn>;

/// What a turn leaves to do: hand back what the program yielded, or wait on handles before advancing the rest — or the cancel, where nothing can wake it.
enum Turned {
    Yielded(Option<OwnedRooted<AnyRef>>),
    Suspended {
        on: Vec<Handle>,
        cancel: Option<OwnedRooted<AnyRef>>,
        rest: Option<OwnedRooted<AnyRef>>,
    },
}

/// Run `entry` turn by turn under `host`, answering what the program yielded.
///
/// Where the program suspends with an exit asked, that suspension's cancel is run to its end, which runs the releases of every scope still open, and the run ends with the code asked. An ending asked from outside the program, which `host` answers a wait with, is an exit asked at that suspension. A suspension on no handle can never be advanced, since no wait could end: it is a deadlock, which asks an exit with code `1` of its own and reports [`DEADLOCK`] on standard error once its cancel has run.
pub fn run_turns(
    store: &mut Store<Guest>,
    instance: &Instance,
    entry: Func,
    host: &(dyn HostOps + Send + Sync),
) -> Result<Option<Rooted<AnyRef>>, wasmtime::Error> {
    let entry = entry.typed::<(), Turn>(&*store)?;
    let advance = instance.get_typed_func::<Option<Rooted<AnyRef>>, Turn>(&mut *store, ADVANCE)?;

    let mut turned = {
        let mut scope = RootScope::new(&mut *store);
        let turn = entry.call(&mut scope, ())?;

        took(&mut scope, turn)?
    };

    loop {
        let (on, cancel, rest) = match turned {
            Turned::Yielded(value) => {
                return Ok(value.map(|value| value.to_rooted(&mut *store)));
            }
            Turned::Suspended { on, cancel, rest } => (on, cancel, rest),
        };
        let deadlocked = on.is_empty() && store.data().exit_asked().is_none();
        let code = match store.data().exit_asked() {
            Some(code) => code,
            None if deadlocked => 1,
            None => match waited(host, on)? {
                Waited::Ready => {
                    turned = step(store, &advance, rest)?;
                    continue;
                }
                Waited::Ending(code) => code,
            },
        };

        // Asked before the cancel runs, so an exit one of its releases asks changes nothing.
        store.data_mut().ask_exit(code);
        finish(store, &advance, cancel, host)?;
        if deadlocked {
            // The report is the host's last word on the run, and a stream that refuses it leaves nothing to say why. One that is a file is written whether or not its reply is waited for.
            let _ = host.handle_write(Handle::Stderr, DEADLOCK.as_bytes().into());
        }

        return Err(wasmtime::Error::from(ExitTrap(code)));
    }
}

/// Advance `description` by one turn.
fn step(
    store: &mut Store<Guest>,
    advance: &Advance,
    description: Option<OwnedRooted<AnyRef>>,
) -> Result<Turned, wasmtime::Error> {
    let mut scope = RootScope::new(store);
    let description = description.map(|description| description.to_rooted(&mut scope));
    let turn = advance.call(&mut scope, description)?;

    took(&mut scope, turn)
}

/// Run `cancel` to its end, waiting where it suspends. Where it suspends on no handle in turn — a release that exits, or waits on nothing — nothing could wake it, and it is told so by its rest, which a driver goes on from while nothing has moved only to pass this on: what waits there is dropped, its own cancel run, and so are the releases deferred before it. Its cancel would not say it: a release makes its wait again wherever it is cancelled, since beside a branch that runs something may yet wake it. An ending asked while it runs asks for what is under way, so the wait it ended is made again.
fn finish(
    store: &mut Store<Guest>,
    advance: &Advance,
    cancel: Option<OwnedRooted<AnyRef>>,
    host: &(dyn HostOps + Send + Sync),
) -> Result<(), wasmtime::Error> {
    let mut turned = step(store, advance, cancel)?;

    loop {
        turned = match turned {
            Turned::Suspended { on, cancel, rest } if !on.is_empty() => {
                match waited(host, on.clone())? {
                    Waited::Ready => step(store, advance, rest)?,
                    Waited::Ending(_) => Turned::Suspended { on, cancel, rest },
                }
            }
            Turned::Suspended { rest, .. } => step(store, advance, rest)?,
            Turned::Yielded(_) => return Ok(()),
        };
    }
}

/// Wait on `on`, and say what ended the wait; a system that refuses the wait refuses the run.
fn waited(host: &(dyn HostOps + Send + Sync), on: Vec<Handle>) -> Result<Waited, wasmtime::Error> {
    host.wait(on)
        .map_err(|refusal| raised("host failure", refusal.0))
}

/// What `turn` leaves to do, its references owned past the scope it was read in.
fn took(
    scope: &mut RootScope<&mut Store<Guest>>,
    (suspended, value, on, cancel, rest): Turn,
) -> Result<Turned, wasmtime::Error> {
    let mut owned = |reference: Option<Rooted<AnyRef>>| {
        reference
            .map(|reference| reference.to_owned_rooted(&mut *scope))
            .transpose()
    };

    match suspended {
        0 => Ok(Turned::Yielded(owned(value)?)),
        _ => {
            let cancel = owned(cancel)?;
            let rest = owned(rest)?;

            Ok(Turned::Suspended {
                on: handles(&mut *scope, on)?,
                cancel,
                rest,
            })
        }
    }
}

/// The handles a suspension waits on, read off the array a `List(Handle)` crosses as. The array is rooted ahead of them, since the engine promises an unrooted reference only until the next one is rooted.
fn handles(
    mut store: impl AsContextMut,
    on: Option<Rooted<AnyRef>>,
) -> Result<Vec<Handle>, wasmtime::Error> {
    let not_a_list = || raised_defect("a turn's handles are not a list");
    let on = on
        .ok_or_else(not_a_list)?
        .as_array(&store)?
        .ok_or_else(not_a_list)?
        .to_rooted(&mut store)?;
    let count = on.len(&store)?;

    (0..count)
        .map(|index| {
            let handle = on
                .get(&store, index)?
                .unwrap_anyref()
                .map(|handle| handle.to_rooted(&mut store))
                .transpose()?;

            handle_of(&mut store, handle.as_ref())
        })
        .collect()
}
