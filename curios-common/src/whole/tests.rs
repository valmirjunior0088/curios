use {
    super::*,
    crate::test_support::*,
    std::{os::unix, path::PathBuf, process::Command},
};

/// What a path leads to is refused where it is a pipe or a device, at its own place and through a link alike, and the pipe unopened, since nobody writes to it. The controls are a file and an empty one, each through a link.
#[test]
fn a_path_that_leads_to_no_file_is_refused() {
    let root = Temporary::new("whole", "kinds");
    fs::create_dir_all(&*root).expect("a scratch directory");
    let linked = |name: &str, target: &Path| -> PathBuf {
        let link = root.join(name);
        unix::fs::symlink(target, &link).expect("the link");
        link
    };
    let pipe = root.join("pipe");
    let made = Command::new("mkfifo").arg(&pipe).status();
    assert!(made.is_ok_and(|status| status.success()), "a pipe is made");

    for path in [
        linked("to-the-pipe", &pipe),
        linked("to-a-device", Path::new("/dev/zero")),
        pipe,
    ] {
        for refused in [read_file(&path).err(), read_text(&path).err()] {
            assert_eq!(
                refused.map(|error| error.to_string()).as_deref(),
                Some("it is neither a file nor a directory"),
                "{}",
                path.display()
            );
        }
    }

    for (name, held) in [("held", "a text"), ("empty", "")] {
        fs::write(root.join(name), held).expect("the file");
        let read = read_text(&linked(&format!("to-{name}"), &root.join(name)));
        assert_eq!(read.ok().as_deref(), Some(held), "{name}");
    }
}

/// A file the system makes up as it is read states no length and goes on, a line or without an end to speak of, or states one it does not reach. Each is refused, where a read that stopped only at the end would take all the memory there is.
#[cfg(target_os = "linux")]
#[test]
fn a_file_that_is_not_as_long_as_it_says_is_refused() {
    for (path, said) in [
        ("/proc/version", "it goes on past the length it states"),
        (
            "/sys/kernel/uevent_seqnum",
            "it ends before the length it states",
        ),
    ] {
        let refused = read_text(Path::new(path)).expect_err("its length is another");
        assert_eq!(refused.to_string(), said, "{path}");
    }
    assert!(read_file(Path::new("/proc/self/pagemap")).is_err());
}
