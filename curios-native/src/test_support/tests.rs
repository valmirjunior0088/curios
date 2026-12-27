use super::*;

/// The engine's sentence for a growth names the bytes it grew by in hex, before the size it grew to, and the one that ends a collection the bytes left alive; a sentence of another kind names none.
#[test]
fn a_figure_is_read_as_the_bytes_the_engine_states() {
    let grew = "  -> grew GC heap by 0x8000000 bytes: new size is 0x10000000 bytes";
    let ended = "============ End GC ===========\n\
                 \t     GC heap capacity = 0x02000000 bytes\n\
                 \tpost-GC live-set size = 0x00027100 bytes\n\
                 \t  GC heap utilization = 0.48%";

    assert_eq!(stated_after(GC_GREW, grew), Some(0x800_0000));
    assert_eq!(stated_after(GC_LEFT, ended), Some(160_000));
    assert_eq!(stated_after(GC_GREW, ended), None);
}
