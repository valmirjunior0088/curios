//! The runner: a measurement of the bench's, taken by name, a group a process of its own, and filed as its measurement's next record.
//!
//! **A group is a process.** What a run draws — the keys its maps hash with, the addresses it is handed, its restore of the prelude — differs between processes, so the span between groups is the span between processes; inside one, the harness turns the contestants a measurement compares round-robin.
//!
//! **Sat in the bench's own build.** Each group is a process of the executable the runner itself is, the build `cargo xbench` made, which every record states ([`Record::built`](crate::Record)): the report compares two records' times, and the counts a pinned build decides, only within one build, so a sitting makes no build of its own. A measurement runs no binary but the bench and what it builds itself.

#[cfg(test)]
mod tests;

use {
    crate::{
        BUILT, Figure, Line, Measurement, Record, Spread, asked, capture, file, held,
        measurement_named, root, subject, taking, today,
    },
    curios::TALLIES,
    curios_profile::{Destination, Perfetto},
    std::{
        env,
        path::Path,
        process::{Command, Stdio},
    },
};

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

    // Before any group sits: sitting under the wrong tools spends the run to produce the wrong record.
    let named = measurement_named(measurement)?;
    let subject = subject(&root)?;
    let pinned = held(&root)?;
    let platform = capture();

    let bench = env::current_exe()
        .map_err(|error| format!("the bench names no executable of its own: {error}"))?;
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
        built: Some(BUILT.to_string()),
        platform,
        pinned,
        figures,
    };

    file(&root, measurement, filed, &record)
}

/// Take `measurement` once in this process, as one recording under the tallies `curios` hands its recorder, printing its readings, and where `trace` names a file, writing Perfetto's trace of the whole taking there. A taking runs at the workspace's root, as the runner sits each group, and `trace` is opened before it moves there, read from where the bench was asked as every command reads a path.
pub fn taken_once(measurement: &Measurement, trace: Option<&Path>) -> Result<(), String> {
    let perfetto = trace
        .map(|path| {
            Perfetto::new(Destination::File(path.to_path_buf()))
                .map_err(|error| format!("{}: {error}", path.display()))
        })
        .transpose()?;
    let cut = perfetto.as_ref().map(Perfetto::cut);
    env::set_current_dir(root())
        .map_err(|error| format!("the workspace's root cannot be entered: {error}"))?;
    taking(TALLIES, perfetto, measurement.take);

    // The file alone reads as the trace of a taking that stopped there.
    match (trace, cut.as_ref().and_then(|cut| cut.get())) {
        (Some(path), Some(error)) => Err(format!(
            "{}: the trace was cut short: {error}",
            path.display()
        )),
        _ => Ok(()),
    }
}
