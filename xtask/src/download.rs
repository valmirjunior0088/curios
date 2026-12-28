//! A file a run pins by its SHA-256: read where a hand placed it, else downloaded, and checked against its digest either way, a failure saying how to place it by hand where it cannot be had; a directory pinned by the digest of its files, one of an archive a forge generates or one of files a site publishes one by one; and the pieces that keep what a download holds, unpacked or as an executable.
//!
//! Whatever the repository takes from the network it takes through here, each tool a step runs and the data its steps and the builds read, so how a pinned file is obtained, checked and kept, and what a run with no network is told, is written once, in the one crate that reaches the network ([`README.md`](../README.md)).
//!
//! **Whole or not at all.** Whatever is kept is written beside its place under a name of this process's own and renamed onto it, so a run that stops midway leaves nothing another reads as the whole, and two runs keeping one thing at once each finish with it whole. The disk is asked for its bytes before the rename ([`write_through`], [`flushed`]), so neither does a machine that stops: a rename may reach a disk ahead of what it names, and what is kept is trusted by its presence from then on. A disk that refuses the asking ends the run, naming the file.

use {
    flate2::read::GzDecoder,
    rustls::crypto::aws_lc_rs,
    sha2::{Digest, Sha256},
    std::{
        fmt::{self, Write},
        fs::{self, File},
        io::{self, ErrorKind, Read},
        os::unix,
        path::{Path, PathBuf},
        process,
        sync::{Arc, mpsc},
        thread,
        time::Duration,
    },
    tar::Archive,
    ureq::{Agent, tls::TlsConfig},
};

/// How long a download waits for anything to come, and how often one that fails is asked again.
#[derive(Debug, Clone)]
pub struct Patience {
    pub wait: Duration,
    /// Where the wait is stated, as a refusal names it: "`config.download_timeout` in `tasks.toml`".
    pub stated: String,
    /// How many times more a download is asked where it fails for what may pass.
    pub retries: u32,
}

impl fmt::Display for Patience {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{:?}, which {} sets", self.wait, self.stated)
    }
}

/// A file a run pins: what it is, where it is published, the digest it must have, and where a run looks for a copy before it downloads one.
pub struct Download<'a> {
    /// What the file is, as the instructions a failure prints name it: "the source a build needs".
    pub what: &'a str,
    /// Where the file is published, at the version the task files pin.
    pub url: &'a str,
    /// The file's SHA-256, in lowercase hexadecimal.
    pub sha256: &'a str,
    /// Where a copy placed by hand stands.
    pub place: &'a Path,
}

/// Why a pinned file could not be had, and how to fetch and place it by hand: what a run is refused with.
#[derive(Debug)]
pub struct Unobtained {
    what: String,
    cause: String,
    /// What to download by hand, what is checked of it and where it goes, said as the instructions say it.
    by_hand: String,
}

impl fmt::Display for Unobtained {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "could not obtain {}:\n  {}\n\nTo run without the network, {}\nthen run again.",
            self.what, self.cause, self.by_hand,
        )
    }
}

impl Download<'_> {
    /// The file's bytes, checked against its digest: the copy at [`place`](Self::place), or else a download, which waits as `patience` says and is not stored.
    pub fn bytes(&self, patience: &Patience) -> Result<Vec<u8>, Unobtained> {
        let Obtained { bytes, origin } =
            obtained(self.place, self.url, patience).map_err(|cause| self.unobtained(cause))?;

        let actual = sha256_hex(&bytes);
        if actual != self.sha256 {
            return Err(self.unobtained(format!(
                "sha256 mismatch over {origin}: expected {}, got {actual}",
                self.sha256
            )));
        }

        Ok(bytes)
    }

    /// `cause`, with how to build offline: the file to fetch by hand, the digest it must have and where to place it.
    fn unobtained(&self, cause: String) -> Unobtained {
        Unobtained {
            what: self.what.to_string(),
            cause,
            by_hand: format!(
                "download this file by hand:\n  {}\nverify it has sha256:\n  {}\nand place it at:\n  {}",
                self.url,
                self.sha256,
                self.place.display()
            ),
        }
    }
}

/// A directory a run pins by the digest of the files it holds: one directory of a gzipped tarball a forge generates at a commit, whose bytes the forge does not hold stable where its contents are — the reason Go's module hash and Nix's `fetchFromGitHub` pin what they unpack.
pub struct Unpacked<'a> {
    /// What the directory is, as the instructions a failure prints name it: "JSONTestSuite's cases".
    pub what: &'a str,
    /// Where the archive is published, at the commit the run pins.
    pub url: &'a str,
    /// The directory kept, from the archive's top, its sole top directory taken as the contents as [`unpack`] takes it: the whole of it where this is empty.
    pub directory: &'a str,
    /// The digest of the files the directory holds, as [`tree_sha256_hex`] writes it.
    pub digest: &'a str,
    /// Where a copy of the archive placed by hand stands, read before the network.
    pub placed: &'a Path,
    /// Where the directory is kept.
    pub place: &'a Path,
}

impl Unpacked<'_> {
    /// Keep the directory at [`place`](Self::place), where it is not kept already ([`keep_directory`]): the archive placed by hand, or else a download, unpacked. The rest of the archive, and the archive itself, are not kept.
    pub fn kept(&self, patience: &Patience) -> Result<(), Unobtained> {
        keep_directory(self.place, self.digest, |partial| {
            let Obtained { bytes, origin } = obtained(self.placed, self.url, patience)?;
            unpack(&bytes, partial).map_err(|error| format!("unpack {origin}: {error}"))?;

            let directory = partial.join(self.directory);
            if !directory.is_dir() {
                return Err(format!("{origin} holds no directory `{}`", self.directory));
            }

            Ok(Unchecked {
                directory,
                over: match self.directory.is_empty() {
                    true => origin.to_string(),
                    false => format!("{} of {origin}", self.directory),
                },
            })
        })
        .map_err(|cause| self.unobtained(cause))
    }

    /// `cause`, with how to fetch the archive by hand and what is checked of it.
    fn unobtained(&self, cause: String) -> Unobtained {
        Unobtained {
            what: self.what.to_string(),
            cause,
            by_hand: format!(
                "download this file by hand:\n  {}\n{} are checked to have the digest:\n  {}\nand place it at:\n  {}",
                self.url,
                match self.directory.is_empty() {
                    true => "its files".to_string(),
                    false => format!("the files of its directory `{}`", self.directory),
                },
                self.digest,
                self.placed.display()
            ),
        }
    }
}

/// A directory a run pins by the digest of the files it holds, each published by itself under one URL, as a standard's own site publishes its data: every file read where a hand placed it or else downloaded, the files checked together against the digest, and the directory kept.
pub struct Gathered<'a> {
    /// What the directory is, as the instructions a failure prints name it: "the Unicode Character Database".
    pub what: &'a str,
    /// The directory the files are published under.
    pub url: &'a str,
    /// Each file's path under the URL, which is its path in the directory kept.
    pub files: &'a [String],
    /// The digest of the files, as [`tree_sha256_hex`] writes it.
    pub digest: &'a str,
    /// Where files placed by hand stand, each at its path, read before the network.
    pub placed: &'a Path,
    /// Where the directory is kept.
    pub place: &'a Path,
}

impl Gathered<'_> {
    /// Keep the directory at [`place`](Self::place), where it is not kept already ([`keep_directory`]): each file a hand placed, or else a download.
    pub fn kept(&self, patience: &Patience) -> Result<(), Unobtained> {
        keep_directory(self.place, self.digest, |partial| {
            let mut by_hand = Vec::new();
            for file in self.files {
                let placed = self.placed.join(file);
                let url = format!("{}/{file}", self.url);
                let Obtained { bytes, origin } = obtained(&placed, &url, patience)?;
                if let Origin::Placed(copy) = origin {
                    by_hand.push(copy.display().to_string());
                }
                let at = partial.join(file);
                if let Some(parent) = at.parent() {
                    fs::create_dir_all(parent).map_err(|error| error.to_string())?;
                }
                write_through(&at, &bytes, 0o644).map_err(|error| error.to_string())?;
            }

            Ok(Unchecked {
                directory: partial.to_path_buf(),
                over: match by_hand.is_empty() {
                    true => "the files".to_string(),
                    false => format!("the files, of which a hand placed {}", by_hand.join(", ")),
                },
            })
        })
        .map_err(|cause| self.unobtained(cause))
    }

    /// `cause`, with how to fetch the files by hand and what is checked of them.
    fn unobtained(&self, cause: String) -> Unobtained {
        let urls = self
            .files
            .iter()
            .map(|file| format!("  {}/{file}", self.url))
            .collect::<Vec<_>>()
            .join("\n");

        Unobtained {
            what: self.what.to_string(),
            cause,
            by_hand: format!(
                "download these files by hand:\n{urls}\nthey are checked together to have the digest:\n  {}\nand place each, at its path under that address, in:\n  {}",
                self.digest,
                self.placed.display()
            ),
        }
    }
}

/// Where a pinned file's bytes were read from, as a refusal of them names it.
enum Origin<'a> {
    /// The copy a hand placed at this path.
    Placed(&'a Path),
    /// What this address answered.
    Downloaded(&'a str),
}

impl fmt::Display for Origin<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Placed(copy) => write!(formatter, "the copy at {}", copy.display()),
            Self::Downloaded(url) => write!(formatter, "the download of {url}"),
        }
    }
}

/// A pinned file's bytes, and where they were read from.
struct Obtained<'a> {
    bytes: Vec<u8>,
    origin: Origin<'a>,
}

/// The bytes a hand placed at `placed`, or else what `url` answers.
fn obtained<'a>(
    placed: &'a Path,
    url: &'a str,
    patience: &Patience,
) -> Result<Obtained<'a>, String> {
    match fs::read(placed) {
        Ok(bytes) => Ok(Obtained {
            bytes,
            origin: Origin::Placed(placed),
        }),
        Err(error) if error.kind() == ErrorKind::NotFound => Ok(Obtained {
            bytes: download(url, patience)?,
            origin: Origin::Downloaded(url),
        }),
        Err(error) => Err(format!("read {}: {error}", placed.display())),
    }
}

/// What was written for a directory to be kept, before its files are checked: the directory that holds them, and what they are and were read from, as a mismatch of their digest names them.
struct Unchecked {
    directory: PathBuf,
    over: String,
}

/// Keep a directory at `place`, where it is not kept already: `fill` writes it at the path beside the place it is handed, where nothing stands, and answers what it wrote ([`Unchecked`]); its files are checked against `digest`, and the directory is renamed onto the place, whole or not at all. A kept directory is trusted by its presence, since only one that checked is renamed there.
fn keep_directory(
    place: &Path,
    digest: &str,
    fill: impl FnOnce(&Path) -> Result<Unchecked, String>,
) -> Result<(), String> {
    if place.is_dir() {
        return Ok(());
    }

    let partial = partial(place);
    let kept = cleared(&partial).and_then(|()| {
        let Unchecked { directory, over } = fill(&partial)?;
        let actual = tree_sha256_hex(&directory)
            .map_err(|error| format!("read {}: {error}", directory.display()))?;
        if actual != digest {
            return Err(format!(
                "digest mismatch over {over}: expected {digest}, got {actual}"
            ));
        }

        rename_whole(&directory, place).map_err(|error| error.to_string())
    });

    kept.and(cleared(&partial))
}

/// Remove the directory at `partial`, where one stands.
fn cleared(partial: &Path) -> Result<(), String> {
    match partial.exists() {
        true => fs::remove_dir_all(partial)
            .map_err(|error| format!("remove {}: {error}", partial.display())),
        false => Ok(()),
    }
}

/// Rename the directory `whole` onto `place`, once the disk has what stands in it ([`flushed`]). Where another run kept one there first, its copy stands.
fn rename_whole(whole: &Path, place: &Path) -> io::Result<()> {
    flushed(whole)?;

    match fs::rename(whole, place) {
        Err(_) if place.is_dir() => Ok(()),
        renamed => renamed,
    }
}

/// Write `bytes` at `at` with the permissions `mode`, and wait until the disk has them: asked on the file as it was written, which hears as well what a disk tells only as a file is closed, and Rust's `File` drops.
fn write_through(at: &Path, bytes: &[u8], mode: u32) -> io::Result<()> {
    let mut file = File::create(at)?;
    io::Write::write_all(&mut file, bytes)?;
    file.set_permissions(unix::fs::PermissionsExt::from_mode(mode))?;

    file.sync_all().map_err(|error| refused_flush(at, &error))
}

/// Wait until the disk has what stands under `directory`: each file, then the directory that names it.
fn flushed(directory: &Path) -> io::Result<()> {
    for entry in fs::read_dir(directory)? {
        let entry = entry?;
        let kind = entry.file_type()?;
        if kind.is_dir() {
            flushed(&entry.path())?;
        } else if kind.is_file() {
            flush(&entry.path())?;
        }
    }

    flush(directory)
}

/// Wait until the disk has the file or the directory at `path`.
fn flush(path: &Path) -> io::Result<()> {
    File::open(path)?
        .sync_all()
        .map_err(|error| refused_flush(path, &error))
}

/// `error`, what a disk answered that was asked for what is at `path`, saying so.
fn refused_flush(path: &Path, error: &io::Error) -> io::Error {
    io::Error::new(
        error.kind(),
        format!("ask the disk for {}: {error}", path.display()),
    )
}

/// The SHA-256 of the files under `directory`, in lowercase hexadecimal: of the lines `<sha256>  <path>` of every file, its path from `directory` with `/` between its parts, sorted by path, each line ending in a newline — what `find . -type f -printf '%P\0' | LC_ALL=C sort -z | xargs -0 sha256sum | sha256sum` prints there, as Go's `h1:` hash is defined over a module's files.
pub fn tree_sha256_hex(directory: &Path) -> io::Result<String> {
    let mut files = Vec::new();
    files_under(directory, "", &mut files)?;
    files.sort();

    let mut lines = String::new();
    for path in files {
        let bytes = fs::read(directory.join(&path))?;
        let _ = writeln!(lines, "{}  {path}", sha256_hex(&bytes));
    }

    Ok(sha256_hex(lines.as_bytes()))
}

/// Every file under `directory`, by its path from the directory the walk began at, `prefix` the path to this one.
fn files_under(directory: &Path, prefix: &str, files: &mut Vec<String>) -> io::Result<()> {
    for entry in fs::read_dir(directory)? {
        let entry = entry?;
        let name = entry.file_name().to_string_lossy().into_owned();
        let path = format!("{prefix}{name}");
        match entry.file_type()?.is_dir() {
            true => files_under(&entry.path(), &format!("{path}/"), files)?,
            false => files.push(path),
        }
    }

    Ok(())
}

/// The SHA-256 of `bytes` in lowercase hexadecimal, as a [`Download`]'s digest is written.
pub fn sha256_hex(bytes: &[u8]) -> String {
    Sha256::digest(bytes)
        .iter()
        .fold(String::new(), |mut hex, byte| {
            let _ = write!(hex, "{byte:02x}");
            hex
        })
}

/// What the gzipped `compressed` decodes to.
pub fn gunzipped(compressed: &[u8]) -> io::Result<Vec<u8>> {
    let mut decoded = Vec::new();
    GzDecoder::new(compressed).read_to_end(&mut decoded)?;

    Ok(decoded)
}

/// Keep `bytes` at `at` as an executable, whole or not at all.
pub fn keep_executable(bytes: &[u8], at: &Path) -> io::Result<()> {
    let partial = partial(at);
    write_through(&partial, bytes, 0o755)?;

    fs::rename(&partial, at)
}

/// Unpack the gzipped tarball `archive` into the directory `into`, whole or not at all: a sole top directory, as a release's `name-version/` is, is taken as the contents, so a path inside holds whatever the archive's top is called. An entry keeps the permissions it was archived with. Where another run kept `into` first, its copy stands.
pub fn unpack(archive: &[u8], into: &Path) -> io::Result<()> {
    let partial = partial(into);
    if partial.exists() {
        fs::remove_dir_all(&partial)?;
    }
    fs::create_dir_all(&partial)?;
    if let Err(error) = Archive::new(GzDecoder::new(archive)).unpack(&partial) {
        fs::remove_dir_all(&partial)?;
        return Err(error);
    }

    let entries = fs::read_dir(&partial)?.collect::<Result<Vec<_>, _>>()?;
    let contents = match entries.as_slice() {
        [sole] if sole.file_type()?.is_dir() => sole.path(),
        _ => partial.clone(),
    };
    let kept = rename_whole(&contents, into);
    // What is left beside the place: the emptied top directory, or the whole copy another run's kept one made unneeded.
    if partial.exists() {
        fs::remove_dir_all(&partial)?;
    }

    kept
}

/// Where this process writes what it keeps at `place` before renaming it there: beside it, under a name no other process writes.
fn partial(place: &Path) -> PathBuf {
    let mut name = place.file_name().unwrap_or_default().to_os_string();
    name.push(format!(".partial-{}", process::id()));

    place.with_file_name(name)
}

/// The most of a body read at once, in bytes.
const PIECE: usize = 64 * 1024;

/// What `ask` answers, asked on a thread of its own and waited for no longer than `wait`: `None` once that is over, the thread left waiting and ended with the run, which the refusal ends.
///
/// The client could hold a wait itself, by a timeout on its socket. But it holds none to one read of a body, only to the whole, which would refuse a slow network a large file; and on Linux a read of a socket that has a timeout fails where the process is stopped and resumed, as Ctrl-Z and `fg` do ([signal(7)](https://man7.org/linux/man-pages/man7/signal.7.html)).
fn within<T: Send + 'static>(
    wait: Duration,
    ask: impl FnOnce() -> T + Send + 'static,
) -> Option<T> {
    let (answer, answered) = mpsc::channel();
    thread::spawn(move || answer.send(ask()));
    match answered.recv_timeout(wait) {
        Ok(answer) => Some(answer),
        Err(mpsc::RecvTimeoutError::Timeout) => None,
        Err(mpsc::RecvTimeoutError::Disconnected) => {
            unreachable!("what is asked ends by an answer, and sends it")
        }
    }
}

/// Why a download failed: what is told of it, and whether it may pass, so that the same is asked again.
struct Failed {
    cause: String,
    may_pass: bool,
}

/// How long a download that failed is left before it is asked again, twice as long each time after the first.
const PAUSE: Duration = Duration::from_secs(1);

/// What `url` answers, asked again where it fails for what may pass, as many times more as `patience` says.
fn download(url: &str, patience: &Patience) -> Result<Vec<u8>, String> {
    asked_again(patience.retries, PAUSE, || asked(url, patience))
}

/// What `ask` answers, asked up to `retries` times more where it fails for what may pass, after `pause` and then twice as long each time. A failure asked again is told as it comes, so that a run that waits says what for.
fn asked_again<T>(
    retries: u32,
    mut pause: Duration,
    mut ask: impl FnMut() -> Result<T, Failed>,
) -> Result<T, String> {
    for _ in 0..retries {
        match ask() {
            Err(Failed {
                cause,
                may_pass: true,
            }) => eprintln!("{cause}\nasked again in {pause:?}"),
            answered => return answered.map_err(|failed| failed.cause),
        }
        thread::sleep(pause);
        pause *= 2;
    }

    ask().map_err(|failed| failed.cause)
}

/// Whether what the client was refused by may pass: a server that says it is not able to answer now, or a network that did not carry the request. An answer that there is no such file stays the answer.
fn may_pass(error: &ureq::Error) -> bool {
    matches!(
        error,
        ureq::Error::StatusCode(408 | 429 | 500..=599)
            | ureq::Error::Io(_)
            | ureq::Error::Timeout(_)
            | ureq::Error::HostNotFound
            | ureq::Error::ConnectionFailed
    )
}

/// What `url` answers, asked once, nothing waited for past `patience`: the head of the answer, from the request on, or more of its body. A body that stops or breaks off may pass, whatever ended it.
fn asked(url: &str, patience: &Patience) -> Result<Vec<u8>, Failed> {
    let agent = Agent::config_builder()
        .tls_config(
            TlsConfig::builder()
                .unversioned_rustls_crypto_provider(Arc::new(aws_lc_rs::default_provider()))
                .build(),
        )
        .build()
        .new_agent();
    let request = agent.get(url);
    let response = within(patience.wait, move || request.call())
        .ok_or_else(|| Failed {
            cause: format!("GET {url} failed: no answer came, after {patience}"),
            may_pass: true,
        })?
        .map_err(|error| Failed {
            cause: format!("GET {url} failed: {error}"),
            may_pass: may_pass(&error),
        })?;
    let failed = |why: &dyn fmt::Display| Failed {
        cause: format!("reading the response from {url} failed: {why}"),
        may_pass: true,
    };

    let mut body = response.into_body().into_reader();
    let mut bytes = Vec::new();
    loop {
        let (rest, read) = within(patience.wait, move || {
            let mut piece = vec![0; PIECE];
            let read = body.read(&mut piece);
            (body, read.map(|length| piece[..length].to_vec()))
        })
        .ok_or_else(|| failed(&format!("no more of it came, after {patience}")))?;
        body = rest;
        match read {
            Ok(piece) if piece.is_empty() => return Ok(bytes),
            Ok(piece) => bytes.extend(piece),
            Err(error) if error.kind() == ErrorKind::Interrupted => {}
            Err(error) => return Err(failed(&error)),
        }
    }
}

#[cfg(test)]
mod tests;
