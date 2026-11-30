//! What crosses as a handle and what is refused as one, and how long a reference keeps what it holds.

use {
    super::*,
    crate::{test_support::*, *},
    wasmtime::{ArrayRef, GcHeapOutOfMemory, I31, RootScope, Store},
};

/// A store as a program runs in, whose heap grows to `heap` bytes.
fn store(heap: usize) -> Store<Guest> {
    start_test_engine();

    guest_store(shared_engine(), heap)
}

/// A standard stream crosses as its constant's number and back, and what a host opened as a reference to that resource and no other.
#[test]
fn a_handle_crosses_as_itself() {
    let mut store = store(GUEST_HEAP);
    let held = Handle::Held(Arc::new(7u32));

    for handle in [Handle::Stdin, Handle::Stdout, Handle::Stderr, held] {
        let reference = handle_ref(&mut store, handle.clone()).unwrap();

        assert_eq!(handle_of(&mut store, Some(&reference)).unwrap(), handle);
    }
}

/// Null is no handle, and neither is a number that is no stream's, anything a program makes, or a reference that holds something else: each is refused.
#[test]
fn what_is_no_handle_is_refused() {
    let mut store = store(GUEST_HEAP);
    let arrays = store.data().arrays();
    let made = ArrayRef::new_from_i8_slice(&mut store, &arrays.bytes, &[1])
        .unwrap()
        .to_anyref();
    let number = AnyRef::from_i31(&mut store, I31::wrapping_u32(3));
    let other = ExternRef::new(&mut store, 7u32).unwrap();
    let other = AnyRef::convert_extern(&mut store, other).unwrap();

    for value in [None, Some(made), Some(number), Some(other)] {
        assert!(handle_of(&mut store, value.as_ref()).is_err());
    }
}

/// A reference keeps what it holds across collections for as long as the program reaches it, and a collection lets go of it after.
#[test]
fn a_collection_lets_go_of_what_no_reference_reaches_and_of_nothing_else() {
    let mut store = store(GUEST_HEAP);
    let resource: Arc<dyn Any + Send + Sync> = Arc::new(7u32);
    let held = Arc::downgrade(&resource);

    {
        let mut reached = RootScope::new(&mut store);
        let reference = handle_ref(&mut reached, Handle::Held(resource)).unwrap();
        for _ in 0..2 {
            reached.as_context_mut().gc(None).unwrap();
        }
        let Handle::Held(kept) = handle_of(&mut reached, Some(&reference)).unwrap() else {
            panic!("a resource is held");
        };
        assert_eq!(kept.downcast_ref::<u32>(), Some(&7));
    }

    assert!(
        held.upgrade().is_some(),
        "nothing is let go of before a collection"
    );
    store.gc(None).unwrap();
    assert!(held.upgrade().is_none());
}

/// A heap that holds no more references refuses the next as one that holds no more arrays does, which is what a run reads as its heap exhausted, and keeps nothing of what it refused.
#[test]
fn a_heap_full_of_handles_is_refused_as_any_full_heap_is() {
    let mut store = store(32 << 20);
    let resource: Arc<dyn Any + Send + Sync> = Arc::new(7u32);
    let refused = loop {
        let before = Arc::strong_count(&resource);
        if let Err(error) = handle_ref(&mut store, Handle::Held(Arc::clone(&resource))) {
            assert_eq!(Arc::strong_count(&resource), before);
            break error;
        }
    };

    assert!(refused.downcast_ref::<GcHeapOutOfMemory<()>>().is_some());
}
