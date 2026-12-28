//! `curios test` as the command line shows it: the subjects a selection declares tests in, each compiled as a test program and narrated as `run` narrates a compile, and one printer of what their tests come to, on each subject's own tree after its build — a node for each test, opened by its path before it runs and closed by how it ended, the subject's tally as the node that closes its tree, and the run's as the last line of every run, each with what its tests took — fed by a source of verdicts. The native source runs each test here, in an instantiation of its own, `[argv0, index]` as the program's name and its one argument, what is compiled, filed and run being the library's (`curios::test_subjects`). A test reports what it found, each check that failed one record through the row its runner answers, read off the records a run that returned hands back and never off an exit code ([`Outcome`]), and writes nothing of it; what only the runner knows or draws — the test's path, how it ended, what a failing test found, a trap's text, the tests the selection skipped — is written here, beneath the test's outcome where it is the test's, from the records and the modules the compile hands back.
//!
//! **A test's own output is never held.** Natively it goes where the test wrote it, as it is written, and the test's host ([`TestHost`]) tells the runner that it wrote; a page's is relayed when its outcome arrives. Either way the first byte ends the line the test's node opened on, and the node closes beneath what was written.
//!
//! **Everything written here is the transcript's**, so a browser run, which keeps its transcript, sends every page that drives it what the terminal showed.

#[cfg(test)]
mod tests;

mod host;
use host::*;

use {
    crate::{
        Access, Failure, How, Opened, Piece, Quoted, Relayed, Reporting, Run, Served, Steps,
        Subject, Taken, Then, Tree, Wrote, alone, apart, bound, keep, kept, port_of, program_tree,
        reader, relay, said, serve_run, settle, total, troubled, url,
    },
    curios::{BrowserModule, Cwasm, Outcome, TargetPayload, TestSubject, Tested, test_subjects},
    curios_browser::{Posted, Stream},
    curios_common::{Code, DEFECT_LINE, Qualifier, Report},
    curios_native::{OsHost, Stop, TestEnd, end_as_signalled, standard_streams},
    curios_package::{Refused, Selection},
    curios_pipeline::{CompileError, Judging, ScheduledTest, TestModule},
    curios_verdict::Verdicts,
    curios_wonder::unwritable_output,
    std::{
        cell::RefCell,
        cmp::Reverse,
        collections::VecDeque,
        io::{self, Write},
        iter,
        sync::Arc,
        time::{Duration, Instant},
    },
};

/// The tally a subject's closing node and the run's last line report, in the order they spell it.
#[derive(Default)]
struct Totals {
    passed: usize,
    failed: usize,
    trapped: usize,
    exited: usize,
    skipped: usize,
}

impl Totals {
    fn all_green(&self) -> bool {
        self.failed == 0 && self.trapped == 0 && self.exited == 0
    }

    fn add(&mut self, other: &Self) {
        self.passed += other.passed;
        self.failed += other.failed;
        self.trapped += other.trapped;
        self.exited += other.exited;
        self.skipped += other.skipped;
    }

    /// The tally: `passed` and `failed` always, since that pair is what the exit code turns on, and the rarer `trapped`, `exited` and `skipped` only when they happened. A count of what went wrong is painted as trouble where it is not zero.
    fn line(&self) -> Piece {
        let wrong = |count: usize, word: &str| match count {
            0 => Piece::from(format_args!("0 {word}")),
            count => troubled(format_args!("{count} {word}")),
        };
        let mut parts = vec![
            Piece::from(format_args!("{} passed", self.passed)),
            wrong(self.failed, "failed"),
        ];
        for (count, word) in [(self.trapped, "trapped"), (self.exited, "exited")] {
            if count > 0 {
                parts.push(wrong(count, word));
            }
        }
        if self.skipped > 0 {
            parts.push(Piece::from(format_args!("{} skipped", self.skipped)));
        }

        Piece::joined(parts, ", ")
    }
}

/// How one test ended, in the vocabulary every source reports in: returned with the outcome its records spell, the exit that reported nothing, or the trap that stopped it. Natively it is what `TestRun::run` answers, read into this once.
pub enum Ending {
    Returned(Outcome),
    Exited(u8),
    Trapped(String),
}

impl Ending {
    /// The ending of a test whose run returned having reported `records`, each the text `/std/Test` writes of one check that failed: a record that spells none, which a test program never reports, is the compiler's own defect, reported as an outcome the runner could not read, after which the run goes on to the next test.
    fn returned(records: &[Vec<u8>]) -> Self {
        match Outcome::of(records) {
            Ok(outcome) => Ending::Returned(outcome),
            Err(why) => Ending::Trapped(format!(
                "unread outcome: the runner could not read what the test reported: {why}\n{DEFECT_LINE}"
            )),
        }
    }
}

impl From<Result<TestEnd, Stop>> for Ending {
    fn from(end: Result<TestEnd, Stop>) -> Self {
        match end {
            Ok(TestEnd::Returned(records)) => Ending::returned(&records),
            Ok(TestEnd::Exited(code)) => Ending::Exited(code),
            Err(stop) => Ending::Trapped(stop.to_string()),
        }
    }
}

/// The lines an outcome is drawn as beneath its test's ending, where only the runner writes: each failed check's steps and statement on a line, the steps leading, and beneath it each value it compared behind its label, in backticks as a report shows what a program writes.
fn drawn(outcome: &Outcome) -> Vec<String> {
    outcome
        .failures
        .iter()
        .flat_map(|check| {
            let stated = check
                .steps
                .iter()
                .chain([&check.statement])
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join(": ");
            let facts = check
                .facts
                .iter()
                .map(|(label, value)| format!("  {label}: {}", Code(value)));

            iter::once(stated).chain(facts)
        })
        .collect()
}

/// Run the tests `selection` declares natively, narrowed to those at or under any of the paths `filters` where any is given, each declared subject filing what it compiled into a cabinet `access` opens. `Ok(true)` when every selected test passed.
pub fn run_tests(
    judging: &Judging,
    selection: Selection,
    access: Access,
    filters: &[String],
) -> Result<bool, CompileError> {
    let mut printer = Printer::new(filters);

    for subject in test_subjects(selection)? {
        let shown = Subject::of(subject.named());
        let verdicts = subject.filed(|cabinet| access.filed(cabinet));
        let (tested, tree) = compiled::<Cwasm>(
            judging,
            &subject,
            &shown,
            verdicts.as_ref(),
            printer.under(),
            Then::More,
        )?;
        printer.took(&tested);

        let run = tested.loaded(&subject)?;
        printer.opened(tree, tested.modules());
        // A subject that schedules nothing has no program to run, and closed as it opened.
        let Some(run) = run else {
            continue;
        };

        for index in 0..tested.scheduled().count() {
            printer.began();
            let frame = Arc::new(Frame::of(printer.testing()));
            let began = Instant::now();
            let mut last_writes = None;
            // Over descriptors of the test's own, so a stream it closes is closed to it alone: the process's are the runner's, and the next test's.
            let end = standard_streams()
                .map_err(|error| {
                    Stop::of(
                        "host failure",
                        format_args!("the test's standard streams could not be opened: {error}"),
                    )
                })
                .and_then(|streams| {
                    run.run(index, |arguments| {
                        let host = OsHost::with_streams(arguments, streams);
                        last_writes = Some(host.last_writes());

                        TestHost::new(host, Arc::clone(&frame))
                    })
                });
            let taken = began.elapsed();
            // Its ending stands behind what the test printed.
            if let Some(last_writes) = &last_writes {
                last_writes.errors_written();
            }
            printer.ended(end.into(), frame.wrote(), taken);
            // Once its ending is said, and before the next test, which may read what this one wrote.
            drop(last_writes);
            // A signal that asked this test to end asked it of the command, whose other tests are not run.
            end_as_signalled();
        }
    }

    printer.finish()
}

/// One subject's test program for the target `P` is built for, compiled or reused, narrated as `run` narrates a compile: a tree for each unit it had to compile, and the subject's own, whose `emit` node lasts until its payload exists — a test program is the whole program the units link into, and its back end is most of what a cold run takes — and whose `store` node says what the cabinet took. One the cabinet held narrates nothing. The subject's tree comes back with the program, for the tests `then` says follow on it.
pub fn compiled<P: TargetPayload>(
    judging: &Judging,
    subject: &TestSubject,
    shown: &Subject,
    verdicts: Option<&Verdicts>,
    under: &[Qualifier],
    then: Then,
) -> Result<(Tested<P>, Tree), CompileError> {
    // Three callbacks write one narration, so it is lent to each in turn.
    let steps = RefCell::new(Steps::tests(shown, subject.manifest(), then));
    let tested = subject.compile(
        judging,
        verdicts,
        under,
        |stage| steps.borrow_mut().reached(&stage),
        |progress| steps.borrow_mut().told(progress, verdicts),
        |file| {
            let mut steps = steps.borrow_mut();
            // Called once the program is built, whose last node is open still.
            steps.closed(How::Done);
            steps.storing(file);
        },
    );
    let mut steps = steps.into_inner();

    steps.ended(&tested);

    tested.map(|tested| (tested, steps.into_tree()))
}

/// The prefix a `--filter` argument names: its path's segments, so `/app/Map`, `/app/Map/` and `app/Map` are one prefix and `/` is the root, which every test stands under.
fn prefix(filter: &str) -> Qualifier {
    Qualifier::from(filter.split('/').filter(|segment| !segment.is_empty()))
}

/// How many of the nearest paths a refusal names.
const NAMED: usize = 3;

/// The refusal of a `filter` no test of `declared` stands at or under, naming the paths nearest it: those sharing the most of its trailing segments, then those the fewest edits away.
fn matching_nothing(filter: &str, declared: &[Qualifier]) -> Box<Report> {
    let mut nearest = declared.iter().map(Qualifier::join).collect::<Vec<_>>();
    // Ordered by path first, so a path two subjects declare is named once and ties fall in its order.
    nearest.sort();
    nearest.dedup();
    nearest.sort_by_key(|path| (Reverse(shared_tail(path, filter)), edits(path, filter)));
    nearest.truncate(NAMED);

    let refused = Refused::of("unknown test").stating(format_args!("no test matches `{filter}`"));
    match nearest.is_empty() {
        true => refused,
        false => refused.stating(format_args!(
            "the nearest: {}",
            nearest
                .iter()
                .map(|path| format!("`{path}`"))
                .collect::<Vec<_>>()
                .join(", ")
        )),
    }
    .about_named("--filter")
}

/// How many trailing segments two test paths share.
fn shared_tail(path: &str, filter: &str) -> usize {
    path.rsplit('/')
        .zip(filter.trim_end_matches('/').rsplit('/'))
        .take_while(|(this, that)| this == that && !this.is_empty())
        .count()
}

/// The edits that turn one path into the other: insertions, deletions and substitutions of a character.
fn edits(path: &str, filter: &str) -> usize {
    let filter = filter.chars().collect::<Vec<_>>();
    let mut row = (0..=filter.len()).collect::<Vec<_>>();
    for (i, left) in path.chars().enumerate() {
        let mut diagonal = row[0];
        row[0] = i + 1;
        for (j, right) in filter.iter().enumerate() {
            let substituted = diagonal + usize::from(left != *right);
            diagonal = row[j + 1];
            row[j + 1] = substituted.min(row[j] + 1).min(diagonal + 1);
        }
    }

    row[filter.len()]
}

/// A subject whose tests are being run: its tree, its scheduled tests yet to end, and what those that ended came to.
struct Hand {
    tree: Tree,
    /// The scheduled tests yet to end, in schedule order, the one in hand first.
    scheduled: VecDeque<ScheduledTest>,
    tally: Totals,
    /// What the tests that ended took together, where any ran.
    spent: Option<Duration>,
}

/// The printer is told of a test only while the subject that schedules it is in hand.
const IN_HAND: &str = "a test is told of while its subject is in hand";

/// What a run of tests comes to, written as it goes on each subject's tree: a node for each scheduled test, the subject's tally as the node that closes its tree, and the run's as the last line where it is not one subject's alone — with every test the subjects declare.
pub struct Printer<'a> {
    /// The `--filter` arguments as written, for a refusal to name.
    filters: &'a [String],
    /// The prefixes every subject's test program schedules the tests at or under: those `filters` name, or the root where none is given.
    under: Vec<Qualifier>,
    /// The run's tally: that of every subject closed so far.
    totals: Totals,
    /// What the tests of every subject closed so far took together, where any ran.
    spent: Option<Duration>,
    /// The subject in hand, from its being taken on to its last scheduled test's end.
    hand: Option<Hand>,
    /// Whether a subject's compile so far selected a test under each of `filters`: one none selected under is refused.
    matched: Vec<bool>,
    /// Every test the subjects compiled so far declare, selected or not: the paths a refused filter is answered with the nearest of.
    declared: Vec<Qualifier>,
    /// What each test that did not pass is found by, in the order they ran: where its name is written, as `--at` takes a place, or its path where no place was kept.
    unpassed: Vec<String>,
}

impl<'a> Printer<'a> {
    pub fn new(filters: &'a [String]) -> Self {
        let under = match filters.is_empty() {
            true => vec![Qualifier::empty()],
            false => filters.iter().map(|filter| prefix(filter)).collect(),
        };

        Self {
            filters,
            under,
            totals: Totals::default(),
            spent: None,
            hand: None,
            matched: vec![false; filters.len()],
            declared: Vec::new(),
            unpassed: Vec::new(),
        }
    }

    /// The prefixes a subject's test program schedules the tests at or under.
    pub fn under(&self) -> &[Qualifier] {
        &self.under
    }

    /// Take what a subject's compile declared and which filters it selected a test under.
    pub fn took<P>(&mut self, tested: &Tested<P>) {
        for (prefix, matched) in self.under.iter().zip(&mut self.matched) {
            *matched |= !tested.unmatched().contains(prefix);
        }
        self.declared.extend(tested.declared().copied());
    }

    /// Take on the subject whose tree is `tree` and whose tests are `modules`: the tests it schedules in the order its program runs them, those it skips counted. One that schedules none closes at once, with its tally.
    pub fn opened(&mut self, tree: Tree, modules: &[TestModule]) {
        self.hand = Some(Hand {
            tree,
            scheduled: modules
                .iter()
                .flat_map(|module| module.scheduled.iter().cloned())
                .collect(),
            tally: Totals {
                skipped: modules.iter().map(|module| module.skipped.len()).sum(),
                ..Totals::default()
            },
            spent: None,
        });
        self.settled();
    }

    /// Close the subject in hand where its last scheduled test has ended: its tally and what its tests took, as the node that closes its tree, folded into the run's.
    fn settled(&mut self) {
        if let Some(hand) = self.hand.take_if(|hand| hand.scheduled.is_empty()) {
            hand.tree.summed(hand.tally.line(), hand.spent);
            self.totals.add(&hand.tally);
            self.spent = match (self.spent, hand.spent) {
                (Some(run), Some(subject)) => Some(run + subject),
                (run, subject) => run.or(subject),
            };
        }
    }

    /// Whether a subject is in hand: one of its scheduled tests is yet to end.
    pub fn in_hand(&self) -> bool {
        self.hand.is_some()
    }

    /// Open the node of the subject in hand's next scheduled test, by its path, before it runs: a test that never ends is the one whose line stands open.
    pub fn began(&mut self) {
        let hand = self.hand.as_mut().expect(IN_HAND);
        let path = hand.scheduled.front().expect(IN_HAND).path.join();

        hand.tree.test(&path);
    }

    /// The tree the test in hand stands on, whose open node what the test writes is relayed as the work of.
    pub fn testing(&self) -> Opened {
        self.hand.as_ref().expect(IN_HAND).tree.opened()
    }

    /// The test whose node is open ended as `ending` after `taken`, having `wrote` of its own or not: its node closed with how it ended, then what only the runner holds — what a failing test found, or a trap's text — and the subject's tally where it was the subject's last.
    pub fn ended(&mut self, ending: Ending, wrote: Wrote, taken: Duration) {
        let hand = self.hand.as_mut().expect(IN_HAND);
        let test = hand.scheduled.pop_front().expect(IN_HAND);
        // A test that did not pass is one its reader goes to, so its ending says where its name is written.
        let place = match &ending {
            Ending::Returned(outcome) if outcome.held() => None,
            _ => test.location.map(|location| location.place(reader())),
        };
        let (word, beneath) = match ending {
            Ending::Returned(outcome) if outcome.held() => {
                hand.tally.passed += 1;

                ("passed".to_string(), Vec::new())
            }
            // What the test found is the runner's to present, beneath its ending, as a trap's text is.
            Ending::Returned(outcome) => {
                hand.tally.failed += 1;

                ("failed".to_string(), drawn(&outcome))
            }
            // The test exited on its own before its run returned, whatever the code: an outcome is reported by a run that returns, never exited with.
            Ending::Exited(code) => {
                hand.tally.exited += 1;

                (format!("exited {code}"), Vec::new())
            }
            Ending::Trapped(trap) => {
                hand.tally.trapped += 1;

                (
                    "trapped".to_string(),
                    trap.lines().map(str::to_string).collect(),
                )
            }
        };

        if !matches!(word.as_str(), "passed") {
            self.unpassed
                .push(place.clone().unwrap_or_else(|| test.path.join()));
        }
        hand.tree
            .ended(&word, taken, place.as_deref(), wrote, &beneath);
        hand.spent = Some(hand.spent.unwrap_or_default() + taken);
        self.settled();
    }

    /// Refuse each filter no subject's compile selected a test under, by name.
    pub fn unmatched(&self) -> Result<(), CompileError> {
        let unmatched = self
            .filters
            .iter()
            .zip(&self.matched)
            .filter(|(_, matched)| !**matched)
            .map(|(filter, _)| *matching_nothing(filter, &self.declared))
            .collect::<Vec<_>>();

        match unmatched.is_empty() {
            true => Ok(()),
            false => Err(CompileError::Failure(unmatched)),
        }
    }

    /// The run's end: where a test did not pass, where each such test is found, a line each in the order they ran, a blank line above and below; then the run's tally as its last line, whatever the run held, with what every test took together where any ran.
    pub fn finished(&self) {
        if !self.unpassed.is_empty() {
            apart();
            said(Piece::joined(
                self.unpassed.iter().cloned().map(Piece::from),
                "\n",
            ));
            apart();
        }
        total(self.totals.line(), self.spent);
    }

    /// Whether every test that ran passed.
    pub fn green(&self) -> bool {
        self.totals.all_green()
    }

    /// The end of a native run: each filter that matched nothing refused by name, and the run's tally.
    pub fn finish(self) -> Result<bool, CompileError> {
        self.unmatched()?;
        self.finished();

        Ok(self.green())
    }
}

/// Serve the tests `selection` declares to a browser on `port`, narrowed to those at or under any of the paths `filters` where any is given, each declared subject filing what it compiled into a cabinet `access` opens: every subject built as a page before anything is served, then the runner at the root, the socket it drives the run over, and the pages beside them one subject at a time, each outcome taken as the step in hand's and written as native writes a test's end, on its subject's tree, named again past the address served. `Ok(true)` when every selected test passed.
pub fn serve_tests(
    judging: &Judging,
    selection: Selection,
    access: Access,
    filters: &[String],
    port: u16,
) -> Result<bool, Failure> {
    // Before the first line, so a page is sent the run whole.
    keep();
    let mut printer = Printer::new(filters);
    // Each served subject's tree and modules, in the order the runner opens its pages.
    let mut planned = VecDeque::new();
    let mut pages = Vec::new();

    for subject in test_subjects(selection)? {
        let shown = Subject::of(subject.named());
        let verdicts = subject.filed(|cabinet| access.filed(cabinet));
        let (tested, tree) = compiled::<BrowserModule>(
            judging,
            &subject,
            &shown,
            verdicts.as_ref(),
            printer.under(),
            Then::Nothing,
        )?;
        printer.took(&tested);

        match tested.page(&subject)? {
            // Its tests are run once every subject is built and the address is said, so its build's tree ends here and its tests stand on one of their own.
            Some(files) => {
                planned.push_back((
                    program_tree(&shown, subject.manifest(), true),
                    tested.modules().to_vec(),
                ));
                pages.push((Served { files }, tested.scheduled().count()));
            }
            // A subject that schedules nothing is never served, and closes as it opens.
            None => printer.opened(tree, tested.modules()),
        }
    }

    // What native says at its end is said before anything is served: a filter matching nothing, which ends the run.
    printer.unmatched()?;
    let Some((tree, modules)) = planned.pop_front() else {
        printer.finished();

        return Ok(printer.green());
    };

    let listener = bound(port)?;
    let port = port_of(&listener)?;

    alone(crate::Step::Serve, url(port, &[]));
    printer.opened(tree, &modules);

    let run = Run::new(
        pages,
        Printing {
            printer: &mut printer,
            planned,
            relayed: Relayed::default(),
        },
    );
    serve_run(&listener, run)?;

    Ok(printer.green())
}

/// A print this process's own stream took whole, as its writes wait until it has.
const WHOLE: Taken<()> = Taken {
    reply: (),
    held: false,
};

/// A browser run's printer, with each served subject yet to be taken on, its tree and its modules, in the order the runner opens its pages: what the run tells of each step, and whose transcript it sends.
struct Printing<'p, 'a> {
    printer: &'p mut Printer<'a>,
    planned: VecDeque<(Tree, Vec<TestModule>)>,
    /// What the test in hand has written, and where its writes stand in their line: what a native test's host holds of it.
    relayed: Relayed,
}

impl Reporting for Printing<'_, '_> {
    fn began(&mut self, _step: curios_browser::Step) {
        self.printer.began();
        self.relayed = Relayed::default();
    }

    /// Relay what a page's test wrote as a native test's own writes fall: the line its node opened on ended ahead of the first byte, then the bytes, each line behind its frame, on this process's stream of the same name, handed on as they come.
    ///
    /// A native test is answered with its own write's failure, and a page's has gone on: so a standard output that takes no more ends the command, as an answer's does ([`unwritable_output`]), and the page says that the command closed the run. What standard error does not take is told to nobody, as a line of the transcript it does not take is.
    fn wrote(&mut self, stream: Stream, bytes: &[u8]) {
        let tree = self.printer.testing();
        match stream {
            Stream::Stdout => {
                let relayed = relay(tree, &mut self.relayed, Quoted::Output, bytes, |framed| {
                    let mut stdout = io::stdout();
                    stdout
                        .write_all(&framed)
                        .and_then(|()| stdout.flush())
                        .map(|()| WHOLE)
                });
                if let Err(error) = relayed {
                    settle();
                    unwritable_output(&error);
                }
            }
            Stream::Stderr => {
                let _ = relay(tree, &mut self.relayed, Quoted::Error, bytes, |framed| {
                    io::stderr().write_all(&framed).map(|()| WHOLE)
                });
            }
        }
    }

    fn took(&mut self, _step: curios_browser::Step, posted: &Posted, taken: Duration) {
        self.printer
            .ended(ending_of(posted), self.relayed.wrote(), taken);

        // The subject's last test closes it, and opens the next subject or ends the run.
        if !self.printer.in_hand() {
            match self.planned.pop_front() {
                Some((tree, modules)) => self.printer.opened(tree, &modules),
                None => self.printer.finished(),
            }
        }
    }

    fn written(&self) -> Vec<u8> {
        kept()
    }
}

/// How a test ended, read off what its page posted: a trap, a return with the records its test reported, or the exit that reported nothing — read once here, as native's end is read into [`Ending`] once, the records through the same reading. A page that posted none of the three, which the harness never does, is read as a trap saying so.
fn ending_of(posted: &Posted) -> Ending {
    match (&posted.trap, posted.reported(), posted.exit_code) {
        (Some(trap), _, _) => Ending::Trapped(trap.clone()),
        (None, Some(Ok(records)), _) => Ending::returned(&records),
        (None, Some(Err(why)), _) => Ending::Trapped(why),
        (None, None, Some(code)) => Ending::Exited(code),
        (None, None, None) => {
            Ending::Trapped("the page reported neither a return, an exit nor a trap".to_string())
        }
    }
}
