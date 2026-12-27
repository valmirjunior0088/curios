//! What a serial open makes of the settings a device reports back, on settings written here, since a pseudo-terminal keeps whatever speed it is set to.

use {
    super::*,
    crate::test_support::{far_end, pseudo_terminal},
};

/// The settings a device reports are held to those asked: a speed it made beside the one asked is that one, and another speed or another frame is refused by its own name.
#[test]
fn a_device_that_took_another_speed_or_frame_is_refused() {
    let (_near, name) = pseudo_terminal();
    let mut applied = tcgetattr(far_end(&name)).expect("its settings");
    let frame = ControlModes::CS8;
    applied.control_modes -= FRAME;
    applied.control_modes |= frame;

    for (asked, made, verdict) in [
        (115_200, 115_200, Ok(())),
        (115_200, 115_384, Ok(())),
        (250_000, 230_400, Err(Failure::SpeedNotTaken)),
        (250_000, 9600, Err(Failure::SpeedNotTaken)),
    ] {
        applied.set_speed(made).expect("a speed the settings hold");
        assert_eq!(
            taken(&applied, asked, frame),
            verdict,
            "{asked} made as {made}"
        );
    }

    applied.set_speed(9600).expect("a speed the settings hold");
    for other in [
        ControlModes::CS7,
        frame | ControlModes::PARENB,
        frame | ControlModes::CSTOPB,
        frame | ControlModes::CRTSCTS,
    ] {
        assert_eq!(
            taken(&applied, 9600, other),
            Err(Failure::FrameNotTaken),
            "{other:?}"
        );
    }
}
