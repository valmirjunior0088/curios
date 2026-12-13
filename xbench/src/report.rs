//! The report: every figure computed from the samples when it is asked, so none can disagree with what it is a figure of.
//!
//! **A difference is proven only where two spans are disjoint.** A figure's span is the least and greatest of what its groups give, and two records whose spans overlap could have produced each other, so the report says `no difference proven` rather than a percentage. The rule assumes nothing about how the samples are distributed, and it errs toward missing a real movement rather than announcing one: a single bad batch widens a span and hides a change, which is the direction worth being wrong in.
//!
//! **A movement is read against each Rust.** Across two records the report compares Curios's time over native Rust's and over Rust's to WebAssembly, a table each, group by group. The contestants ran interleaved in each group, so what moved the machine during a group or between the two sittings reaches all and cancels in a ratio; what moved the engine alone moves the first ratio and leaves the second where it was.
//!
//! **No figure states a precision its span does not support.** Every number is rounded to the place of the first significant digit of its half-span, so a median of 438.2 with a span of six milliseconds prints as 438.

#[cfg(test)]
mod tests;

use {
    crate::{CONTESTANTS, Figure, Measure, Record, WORKLOADS, named},
    std::fmt::Write,
};

/// The anchors every other contestant is read against, within a record and across two: Rust native, the ceiling, and Rust to WebAssembly on the engine Curios runs on, so the second ratio is what the code Curios emits costs beside a WebAssembly compiler's, apart from what the engine costs against native.
const CONTROLS: [&str; 2] = ["rust", "rust-wasm"];

/// What a cell reads where there is nothing to state in it: a ratio a row has none of, a figure taken at no size, or one a record does not hold.
const NOTHING: &str = "—";

/// The subject, whose movement the bench exists to report.
const SUBJECT: &str = "curios";

/// What a figure's groups amount to, as the report reads them: the median of their medians, and the span about it.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Spanned {
    /// The median of the group medians.
    middle: f64,
    /// The least group median, and the greatest: between them is the span a difference must clear.
    least: f64,
    most: f64,
}

/// The middle of `samples`.
///
/// A batch is summarised by its median rather than its mean because a mean is pulled by one slow execution, and one slow execution is what a machine running anything else produces.
fn median(samples: &[f64]) -> Option<f64> {
    if samples.is_empty() {
        return None;
    }

    let mut sorted = samples.to_vec();
    sorted.sort_by(f64::total_cmp);

    let middle = sorted.len() / 2;
    Some(match sorted.len() % 2 {
        0 => (sorted[middle - 1] + sorted[middle]) / 2.0,
        _ => sorted[middle],
    })
}

/// The median of what each group gave, and the least and greatest of it.
fn spanned(values: &[f64]) -> Option<Spanned> {
    Some(Spanned {
        middle: median(values)?,
        least: values.iter().copied().fold(f64::INFINITY, f64::min),
        most: values.iter().copied().fold(f64::NEG_INFINITY, f64::max),
    })
}

/// What `groups` amount to: the median of each group's median, and the least and greatest of them.
pub fn figure(groups: &[Vec<f64>]) -> Option<Spanned> {
    spanned(
        &groups
            .iter()
            .filter_map(|group| median(group))
            .collect::<Vec<_>>(),
    )
}

/// `subject` over `against`, group by group: each group's median of the one over the other's in the same group, where the two ran interleaved, so what disturbed the machine during it reaches both and cancels.
fn relative(subject: &[Vec<f64>], against: &[Vec<f64>]) -> Option<Spanned> {
    spanned(
        &subject
            .iter()
            .zip(against)
            .filter_map(|(subject, against)| Some(median(subject)? / median(against)?))
            .collect::<Vec<_>>(),
    )
}

impl Spanned {
    /// Half the span, which is the resolution every figure read from it is stated to.
    fn half(&self) -> f64 {
        (self.most - self.least) / 2.0
    }
}

/// `value` written to the place of the first significant digit of `half`.
fn stated(value: f64, half: f64) -> String {
    let places = match half > 0.0 {
        true => (-half.log10().floor()).clamp(0.0, 3.0) as usize,
        false => 3,
    };

    format!("{value:.places$}")
}

/// How many times `figure` is `against`, stated to the resolution the wider of the two supports.
fn times(figure: &Spanned, against: &Spanned) -> String {
    let ratio = figure.middle / against.middle;
    // The ratio's own resolution: a fraction is only as sharp as the figures it divides.
    let half = ratio * (figure.half() / figure.middle + against.half() / against.middle);

    format!("{}×", stated(ratio, half.max(0.001)))
}

/// Whether two spans could not have produced each other.
fn moved(before: &Spanned, after: &Spanned) -> bool {
    after.most < before.least || after.least > before.most
}

/// How a table names `contestant`.
fn titled(contestant: &str) -> &str {
    CONTESTANTS
        .iter()
        .find(|named| named.name == contestant)
        .map_or(contestant, |named| named.title)
}

/// The size `record` timed `workload` at, as its contestants' figures record it, where it timed the workload at all.
fn sized(record: &Record, workload: &str) -> Option<u64> {
    CONTESTANTS.iter().find_map(|contestant| {
        record
            .figure(&named(workload, contestant.name), Measure::Microseconds)?
            .size
    })
}

/// A Markdown table with every cell left-aligned and its columns padded for a terminal. Each row has one cell per header.
fn tabulated(headers: &[&str], rows: &[Vec<String>]) -> String {
    let widths = headers
        .iter()
        .enumerate()
        .map(|(column, header)| {
            rows.iter()
                .map(|row| row[column].chars().count())
                .chain([header.chars().count(), 4])
                .max()
                .unwrap_or(4)
        })
        .collect::<Vec<_>>();

    let mut out = String::new();
    let mut row = |cells: &[String]| {
        out.push('|');
        for (cell, width) in cells.iter().zip(&widths) {
            let _ = write!(out, " {cell:<width$} |");
        }
        out.push('\n');
    };

    row(&headers
        .iter()
        .map(|header| header.to_string())
        .collect::<Vec<_>>());
    row(&widths
        .iter()
        .map(|width| "-".repeat(*width))
        .collect::<Vec<_>>());
    for cells in rows {
        row(cells);
    }

    out
}

/// One workload's table in `measure`, over however its samples are held: the contestants least first, each with its span and how many times Rust it is.
pub fn table(
    title: &str,
    letter: &str,
    size: u64,
    measure: Measure,
    rows: &[(&str, Vec<Vec<f64>>)],
) -> String {
    let mut figures = rows
        .iter()
        .filter_map(|(contestant, groups)| Some((*contestant, figure(groups)?)))
        .collect::<Vec<_>>();
    let controls = CONTROLS.map(|control| {
        let figure = figures
            .iter()
            .find(|(contestant, _)| *contestant == titled(control))
            .map(|(_, figure)| *figure);

        (titled(control), figure)
    });
    figures.sort_by(|(_, left), (_, right)| left.middle.total_cmp(&right.middle));

    let mut rows = Vec::new();
    for (contestant, figure) in figures {
        let half = figure.half();
        // Curios is the subject, so its row stands out.
        let mark = if contestant == titled(SUBJECT) {
            "**"
        } else {
            ""
        };
        let mut cells = vec![
            format!("{mark}{contestant}{mark}"),
            format!(
                "{mark}{} {}{mark}",
                stated(figure.middle, half),
                measure.stated()
            ),
            format!(
                "{}–{}",
                stated(figure.least, half),
                stated(figure.most, half)
            ),
        ];
        for (title, control) in controls {
            let against = match control {
                Some(control) if contestant != title => times(&figure, &control),
                _ => NOTHING.to_string(),
            };
            cells.push(format!("{mark}{against}{mark}"));
        }
        rows.push(cells);
    }

    let counted = match measure {
        Measure::Microseconds => String::new(),
        other => format!(", {}", other.name()),
    };

    let against = CONTROLS.map(|control| format!("× {}", titled(control)));
    let mut headers = vec!["Contestant", "Median", "Span"];
    headers.extend(against.iter().map(String::as_str));

    format!(
        "### `{title}` ({letter} = {size}){counted}\n\n{}",
        tabulated(&headers, &rows)
    )
}

/// What a record says of itself, ahead of its tables.
fn header(number: usize, record: &Record) -> String {
    let pinned = record
        .pinned
        .iter()
        .map(|pin| format!("{} {}", pin.tool, pin.version))
        .collect::<Vec<_>>()
        .join(", ");

    format!(
        "# Record {number:02} — taken {}\n\n- **subject** {}\n- **built** {}\n- **machine** {}\n- **state** {}\n- **software** {}\n- **pinned** {pinned}\n",
        record.taken,
        record.subject,
        build_of(record),
        record.platform.machine,
        record.platform.state,
        record.platform.software,
    )
}

/// The record numbered `number`, in full: what it says of itself, then a table per workload it measured and measure it counted it in.
pub fn one(number: usize, record: &Record) -> String {
    let mut out = header(number, record);

    for workload in WORKLOADS {
        let Some(size) = sized(record, workload.name) else {
            continue;
        };
        // `sized` found a contestant's time, so the table has a row.
        let rows = CONTESTANTS
            .iter()
            .filter_map(|contestant| {
                let figure = record.figure(
                    &named(workload.name, contestant.name),
                    Measure::Microseconds,
                )?;
                Some((contestant.title, figure.stated()))
            })
            .collect::<Vec<_>>();

        let _ = write!(
            out,
            "\n{}",
            table(
                workload.title,
                workload.letter,
                size,
                Measure::Microseconds,
                &rows
            )
        );
    }

    out
}

/// A platform line two records differ in, across which a comparison in some measure is refused: its name, and what each record says of it, as a reader compares them.
struct Crossed {
    line: &'static str,
    before: String,
    after: String,
}

/// The build `record` states it was sat in, quoted, or that it states none: a record taken before the bench sat in the build it runs as, which differs from any build one states.
fn build_of(record: &Record) -> String {
    record
        .built
        .as_deref()
        .map_or_else(|| "unstated".to_string(), |built| format!("{built:?}"))
}

/// The platform line `before` and `after` differ in that a comparison in `measure` is refused across ([`Measure::gated`]), where there is one: the build the bench was sat in counts as a pin does.
///
/// The software line is never among these. A kernel or microcode update that moves a figure moves Rust with Curios, and the ratio a comparison reads cancels it, so gating on it would strand the record at every patch for nothing.
fn crossed(before: &Record, after: &Record, measure: Measure) -> Option<Crossed> {
    let gated = measure.gated();
    let differs = |line, before: String, after: String| {
        (before != after).then_some(Crossed {
            line,
            before,
            after,
        })
    };
    // A pin is spelled as the tool and the version it holds, the pair a reader compares.
    let pairs = |record: &Record| {
        format!(
            "{:?}",
            record
                .pinned
                .iter()
                .map(|pin| (pin.tool.clone(), pin.version.clone()))
                .collect::<Vec<_>>()
        )
    };

    let quoted = |text: &str| format!("{text:?}");
    let machine = || {
        differs(
            "machine",
            quoted(&before.platform.machine),
            quoted(&after.platform.machine),
        )
    };
    let state = || {
        differs(
            "state",
            quoted(&before.platform.state),
            quoted(&after.platform.state),
        )
    };
    let pinned = || differs("pinned", pairs(before), pairs(after));
    let built = || differs("built", build_of(before), build_of(after));

    gated
        .machine
        .then(machine)
        .flatten()
        .or_else(|| gated.state.then(state).flatten())
        .or_else(|| gated.pins.then(pinned).flatten())
        .or_else(|| gated.pins.then(built).flatten())
}

/// Why `before` and `after` cannot be compared in `measure`, where they cannot, as the cross-language measurement's report states it.
fn incomparable(before: &Record, after: &Record, measure: Measure) -> Option<String> {
    crossed(before, after, measure).map(|crossed| {
        format!(
            "  {}  {}\n       -> {}",
            crossed.line, crossed.before, crossed.after
        )
    })
}

/// Whether `is` moved from `was`, as two spans prove it or do not.
fn movement(was: &Spanned, is: &Spanned) -> String {
    match moved(was, is) {
        false => "no difference proven".to_string(),
        true => format!(
            "moved, {}%",
            stated(
                (is.middle - was.middle) / was.middle * 100.0,
                was.half().max(is.half()) / was.middle * 100.0
            )
        ),
    }
}

/// What a workload's figure did between two records: not compared where its size changed, and otherwise moved or not as its two spans say.
fn verdict(workload: &str, before: &Record, after: &Record, was: &Spanned, is: &Spanned) -> String {
    // The size is held by each figure rather than over the record: a workload resized, or one entering the record later, says so on its own row and leaves every other row comparable.
    match (sized(before, workload), sized(after, workload)) {
        (Some(then), Some(now)) if then != now => format!("sized {then}, then {now}; not compared"),
        _ => movement(was, is),
    }
}

/// The two records' times, read as Curios over each control group by group, a table a control, where they compare at all: Rust (Native)'s always, and Rust (WebAssembly)'s where both records time it.
fn times_compared(before: &Record, after: &Record) -> String {
    if let Some(why) = incomparable(before, after, Measure::Microseconds) {
        return format!("Not comparable.\n\n```\n{why}\n```\n");
    }

    CONTROLS
        .iter()
        .enumerate()
        .filter_map(|(index, control)| {
            let rows = rows_against(before, after, control);
            (index == 0 || !rows.is_empty()).then(|| {
                let title = titled(control);
                let was = format!("Was, × {title}");
                let is = format!("Is, × {title}");
                tabulated(&["Workload", was.as_str(), is.as_str(), ""], &rows)
            })
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// A row for each workload both records read Curios over `control` on: the ratio each holds, group by group, and whether it moved.
fn rows_against(before: &Record, after: &Record, control: &str) -> Vec<Vec<String>> {
    let mut rows = Vec::new();
    for workload in WORKLOADS {
        let read = |record: &Record| {
            let groups = |contestant| {
                Some(
                    record
                        .figure(&named(workload.name, contestant), Measure::Microseconds)?
                        .stated(),
                )
            };
            relative(&groups(SUBJECT)?, &groups(control)?)
        };
        let (Some(was), Some(is)) = (read(before), read(after)) else {
            continue;
        };

        let half = was.half().max(is.half());
        rows.push(vec![
            format!("`{}`", workload.name),
            format!("{}×", stated(was.middle, half)),
            format!("{}×", stated(is.middle, half)),
            verdict(workload.name, before, after, &was, &is),
        ]);
    }

    rows
}

/// What changed between two records, where anything can be said of it at all: their times.
pub fn compare(number: usize, before: &Record, after: &Record) -> String {
    format!(
        "## Record {:02} → {number:02}\n\n{}",
        number - 1,
        times_compared(before, after)
    )
}

/// Every record so far: each in full, with what changed between consecutive ones.
pub fn report(records: &[Record]) -> String {
    let Some((first, rest)) = records.split_first() else {
        return "No record filed. `cargo xbench measure cross_language_measurements` takes the first.\n".to_string();
    };

    let mut out = one(0, first);
    for (number, record) in rest.iter().enumerate() {
        let _ = write!(
            out,
            "\n{}\n{}",
            one(number + 1, record),
            compare(number + 1, &records[number], record)
        );
    }

    out
}

/// How a figure's size reads in a table: the size, or a dash where it is taken at none.
fn sized_as(size: Option<u64>) -> String {
    size.map_or(NOTHING.to_string(), |size| size.to_string())
}

/// A figure's median in the unit it is stated in, at the resolution `half` supports.
fn median_of(spanned: &Spanned, half: f64, measure: Measure) -> String {
    format!(
        "{} {}",
        in_unit(spanned.middle, half, measure),
        measure.stated()
    )
    .trim_end()
    .to_string()
}

/// `value` stated to the place `half` supports, and never past the unit where `measure` counts whole things.
fn in_unit(value: f64, half: f64, measure: Measure) -> String {
    match measure.whole() {
        true => stated(value, half.max(1.0)),
        false => stated(value, half),
    }
}

/// A record of any measurement but the cross-language one, in full: what it says of itself, then each figure's median and span in the unit it is stated in.
pub fn figures_one(number: usize, record: &Record) -> String {
    let rows = record
        .figures
        .iter()
        .filter_map(|read| {
            let spanned = figure(&read.stated())?;
            let half = spanned.half();
            Some(vec![
                format!("`{}`", read.name),
                sized_as(read.size),
                median_of(&spanned, half, read.measure),
                format!(
                    "{}–{}",
                    in_unit(spanned.least, half, read.measure),
                    in_unit(spanned.most, half, read.measure)
                ),
            ])
        })
        .collect::<Vec<_>>();

    format!(
        "{}\n{}",
        header(number, record),
        tabulated(&["Figure", "Size", "Median", "Span"], &rows)
    )
}

/// Whether two figures read one value between them: every reading of each the same.
fn read_alike(earlier: &Figure, later: &Figure) -> bool {
    let mut readings = earlier.readings.iter().chain(&later.readings).flatten();

    readings
        .next()
        .is_some_and(|first| readings.all(|other| other == first))
}

/// What changed between two records of a measurement, figure by figure: each compared as far as its measure carries it, and refused, naming the line, where the records differ in one its measure is gated by. A figure only one record holds has a row saying so, `new` in the later and `gone` from it, since a measurement that names a figure for what it found reads its result as one appearing or leaving. A figure both read as one value has no row and is counted in a closing line, so what changed is not lost among what did not.
pub fn figures_compare(number: usize, before: &Record, after: &Record) -> String {
    let mut rows = Vec::new();
    let mut alike = 0usize;
    for read in &after.figures {
        let Some(is) = figure(&read.stated()) else {
            continue;
        };
        let Some(earlier) = before.figure(&read.name, read.measure) else {
            rows.push(vec![
                format!("`{}`", read.name),
                sized_as(read.size),
                NOTHING.to_string(),
                median_of(&is, is.half(), read.measure),
                "new".to_string(),
            ]);
            continue;
        };
        let Some(was) = figure(&earlier.stated()) else {
            continue;
        };

        let half = was.half().max(is.half());
        let said = match crossed(before, after, read.measure) {
            Some(crossed) => format!("not compared: the {} differs", crossed.line),
            None if earlier.size != read.size => format!(
                "sized {}, then {}; not compared",
                sized_as(earlier.size),
                sized_as(read.size)
            ),
            None if read_alike(earlier, read) => {
                alike += 1;
                continue;
            }
            None => movement(&was, &is),
        };
        rows.push(vec![
            format!("`{}`", read.name),
            sized_as(read.size),
            median_of(&was, half, read.measure),
            median_of(&is, half, read.measure),
            said,
        ]);
    }
    for held in &before.figures {
        if after.figure(&held.name, held.measure).is_some() {
            continue;
        }
        let Some(was) = figure(&held.stated()) else {
            continue;
        };
        rows.push(vec![
            format!("`{}`", held.name),
            sized_as(held.size),
            median_of(&was, was.half(), held.measure),
            NOTHING.to_string(),
            "gone".to_string(),
        ]);
    }

    let mut out = format!("## Record {:02} → {number:02}\n", number - 1);
    if !rows.is_empty() {
        let _ = write!(
            out,
            "\n{}",
            tabulated(&["Figure", "Size", "Was", "Is", ""], &rows)
        );
    }
    match alike {
        0 => {}
        1 => out.push_str("\n1 figure reads as before.\n"),
        alike => {
            let _ = writeln!(out, "\n{alike} figures read as before.");
        }
    }

    out
}

/// Every record of `measurement` so far, any but the cross-language one: each in full, with what changed between consecutive ones.
pub fn figures_report(measurement: &str, records: &[Record]) -> String {
    let Some((first, rest)) = records.split_first() else {
        return format!(
            "No record of {measurement} filed. `cargo xbench measure {measurement}` takes the first.\n"
        );
    };

    let mut out = figures_one(0, first);
    for (number, record) in rest.iter().enumerate() {
        let _ = write!(
            out,
            "\n{}\n{}",
            figures_one(number + 1, record),
            figures_compare(number + 1, &records[number], record)
        );
    }

    out
}
