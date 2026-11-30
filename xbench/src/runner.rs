//! The runner: a measurement of the bench's, taken by name, a group a process of its own, and filed as its measurement's next record.
//!
//! **A group is a process.** What a run draws — the keys its maps hash with, the addresses it is handed, its restore of the prelude — differs between processes, so the span between groups is the span between processes; inside one, the harness turns the contestants a measurement compares round-robin.
//!
//! **Built in release.** A figure is the compiler a user runs, without the checks a debug build keeps, which move counts as well as times: `cargo xbench` runs the bench in the dev profile, so the runner builds it in release and sits each group in that build. The `curios` a measurement runs beside it is built first, in an invocation of its own, so that no feature the bench asks of a dependency the two share reaches the compiler that ships.

#[cfg(test)]
mod tests;

use {
    crate::{
        Figure, Line, Measurement, Record, Spread, asked, capture, file, filing, held,
        measurement_named, phases, root, subject, today,
    },
    serde::Deserialize,
    std::{
        fs,
        path::{self, Path, PathBuf},
        process::{Command, Stdio},
    },
};

/// What cargo says of an artifact it built, as much of it as names the bench's executable.
#[derive(Deserialize)]
struct Built {
    reason: String,
    target: Target,
    #[serde(default)]
    executable: Option<PathBuf>,
}

/// The target an artifact was built for.
#[derive(Deserialize)]
struct Target {
    name: String,
}

/// Build the shipped `curios` in release and then the bench beside it, and name the executable a group sits in. A measurement runs that `curios` as its language server and as the compiler of the programs it starts as processes, so each is built in a Cargo invocation of its own: built in the bench's, the compiler takes the features the bench's twin runner asks of Wasmtime, and the launcher it embeds refuses the machine code it then compiles.
fn built(root: &Path) -> Result<PathBuf, String> {
    released(root, "curios")?;

    released(root, "xbench")
}

/// Build the binary `package` names in release, in a Cargo invocation of its own, and name its executable.
fn released(root: &Path, package: &str) -> Result<PathBuf, String> {
    let built = Command::new("cargo")
        .args([
            "build",
            "--release",
            "--package",
            package,
            "--bin",
            package,
            "--message-format=json-render-diagnostics",
        ])
        .current_dir(root)
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .output()
        .map_err(|error| format!("cargo did not start: {error}"))?;
    if !built.status.success() {
        return Err(format!("`{package}` did not build: {}", built.status));
    }

    String::from_utf8_lossy(&built.stdout)
        .lines()
        .filter_map(|line| serde_json::from_str::<Built>(line).ok())
        .filter(|built| built.reason == "compiler-artifact" && built.target.name == package)
        .find_map(|built| built.executable)
        .ok_or_else(|| format!("cargo named no executable of `{package}`"))
}

/// One group of `measurement`: a process of `bench` of its own, and the readings it printed, or why it failed, in which case nothing is filed.
fn sat(bench: &Path, measurement: &str, root: &Path) -> Result<Vec<Line>, String> {
    let ran = Command::new(bench)
        .args(["sit", measurement])
        .current_dir(root)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .output()
        .map_err(|error| format!("{} did not start: {error}", bench.display()))?;
    if !ran.status.success() {
        return Err(format!(
            "{measurement} failed, so nothing is filed: {}",
            ran.status
        ));
    }

    String::from_utf8_lossy(&ran.stdout)
        .lines()
        .filter_map(Line::read)
        .collect()
}

/// Each figure the groups read, its readings by group, in the order they first read them: refused where a figure is read in some invocations and not others, or at two sizes.
fn grouped(sittings: Vec<Vec<Line>>) -> Result<Vec<Figure>, String> {
    let groups = sittings.len();
    let mut figures: Vec<Figure> = Vec::new();
    for (group, lines) in sittings.into_iter().enumerate() {
        for line in lines {
            let at = match figures
                .iter()
                .position(|figure| figure.name == line.name && figure.measure == line.measure)
            {
                Some(at) => at,
                None => {
                    figures.push(Figure {
                        name: line.name.clone(),
                        measure: line.measure,
                        size: line.size,
                        readings: vec![Vec::new(); groups],
                    });
                    figures.len() - 1
                }
            };
            let figure = &mut figures[at];
            if figure.size != line.size {
                return Err(format!(
                    "{} is read at size {:?} and at size {:?}",
                    figure.name, figure.size, line.size
                ));
            }
            figure.readings[group].push(line.value);
        }
    }

    if let Some(figure) = figures
        .iter()
        .find(|figure| figure.readings.iter().any(Vec::is_empty))
    {
        return Err(format!(
            "{} is read in some groups and not in others",
            figure.name
        ));
    }
    if figures.is_empty() {
        return Err("the measurement read no figure".to_string());
    }

    Ok(figures)
}

/// Refuse figures `measurement`'s spread does not describe: read by a measurement stated to repeat, one that moves from run to run, which its groups are too few to compare, and one that did not repeat ([`repeated`]); or none that moves read by one stated to move, which spends groups on readings that repeat.
fn spread_held(measurement: &Measurement, figures: &[Figure]) -> Result<(), String> {
    let moving = figures.iter().find(|figure| figure.measure.moves());

    match (measurement.spread, moving) {
        (Spread::Repeats, Some(figure)) => Err(format!(
            "{} is stated to repeat, and reads {} in {}, which moves from run to run",
            measurement.name,
            figure.name,
            figure.measure.name()
        )),
        (Spread::Repeats, None) => repeated(measurement, figures),
        (Spread::Moves, None) => Err(format!(
            "{} is stated to move, and every figure it reads repeats",
            measurement.name
        )),
        (Spread::Moves, Some(_)) => Ok(()),
    }
}

/// Refuse a figure that `measurement`, stated to repeat, did not read once in each group and alike in all: read again inside a group it is several things under one name, which a report reads as one, and read otherwise in another group it does not repeat.
fn repeated(measurement: &Measurement, figures: &[Figure]) -> Result<(), String> {
    for figure in figures {
        if let Some(group) = figure.readings.iter().find(|group| group.len() > 1) {
            return Err(format!(
                "{} is stated to repeat, and reads {} {} times in one group, where a figure that repeats is read once",
                measurement.name,
                figure.name,
                group.len()
            ));
        }

        let mut readings = figure.readings.iter().flatten();
        if let Some(first) = readings.next()
            && let Some(other) = readings.find(|other| *other != first)
        {
            return Err(format!(
                "{} is stated to repeat, and reads {} as {first} in one group and as {other} in another",
                measurement.name, figure.name
            ));
        }
    }

    Ok(())
}

/// Take a sitting of the measurement `measurement` and file it as its next record, numbered after `filed`, the ones already filed.
pub fn measurement_sitting(measurement: &str, filed: usize) -> Result<(), String> {
    let root = root();

    // Before anything is built: building with the wrong compiler and measuring it afterwards spends the run to produce the wrong record.
    let named = measurement_named(measurement)?;
    let subject = subject(&root)?;
    let pinned = held(&root)?;
    let platform = capture();

    let bench = built(&root)?;
    let mut sittings = Vec::new();
    let groups = named.spread.groups();
    for group in 1..=groups {
        eprintln!(">> {measurement}, group {group} of {groups}");
        sittings.push(sat(&bench, measurement, &root)?);
    }
    let figures = grouped(sittings)?;
    spread_held(named, &figures)?;

    let record = Record {
        taken: today(&asked("date", &["-I"], &root)?)?,
        subject,
        platform,
        pinned,
        figures,
    };

    file(&root, measurement, filed, &record)
}

/// Take `measurement` once in this process, printing its readings, and where `stream` asks for one, file the stream of its phase there ([`filing`]): refused, with nothing left filed, where the measurement ran no phase or more than one, a stream being one phase's.
pub fn taken_once(measurement: &Measurement, stream: Option<PathBuf>) -> Result<(), String> {
    if let Some(stream) = &stream {
        filing(stream.clone());
    }
    (measurement.take)();

    match (stream, phases()) {
        (None, _) | (Some(_), 1) => Ok(()),
        (Some(stream), phases) => {
            // A stream of the first phase alone would read as the measurement's.
            let _ = fs::remove_file(&stream);

            Err(format!(
                "{} ran {phases} phases, and a stream holds one phase's: nothing is filed at {}",
                measurement.name,
                stream.display()
            ))
        }
    }
}

/// Take the measurement `measurement` once in a release build of the bench and file the stream its phase recorded at `stream`, and no record: a profile is read, by `curios profile` and by Perfetto, and never cited, so nothing is held to a pin and no reading is kept.
pub fn measurement_profile(measurement: &str, stream: &Path) -> Result<(), String> {
    let root = root();
    measurement_named(measurement)?;
    // A path is read from where the bench was asked, as every command reads one, and a sitting runs at the workspace's root.
    let stream = path::absolute(stream)
        .map_err(|error| format!("{} names no place: {error}", stream.display()))?;

    let bench = built(&root)?;
    let ran = Command::new(&bench)
        .args(["sit", measurement, "--stream"])
        .arg(&stream)
        .current_dir(&root)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::inherit())
        .status()
        .map_err(|error| format!("{} did not start: {error}", bench.display()))?;

    match ran.success() {
        true => Ok(()),
        false => Err(format!(
            "{measurement} failed, so no stream is filed: {ran}"
        )),
    }
}
