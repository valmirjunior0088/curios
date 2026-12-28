use {
    crate::{Kind, SourceName, Style, read_text},
    curios_archive::PathText,
    curios_unicode::{
        EastAsianWidth, GraphemeBreak, east_asian_width, grapheme_break, graphemes,
        is_emoji_presentation,
    },
    std::{
        fmt,
        hash::{Hash, Hasher},
        io, iter,
        path::{Path, PathBuf},
        sync::{Arc, OnceLock},
    },
};

/// The widest a line of Curios is written within, in scalar values, and the width the formatter writes a file within where nothing states a narrower one: the formatter writes past the width it is given only what nothing can break, a long literal or a comment, and a report quotes a line longer than this as a window this wide around its marks, so every other line the formatter wrote is quoted whole.
pub const MAX_LINE_WIDTH: usize = 100;

/// The columns `cluster` takes on a terminal, which is what a caret under it is padded and drawn by: two where it holds a scalar East Asian Width calls wide or fullwidth, one that presents as an emoji, or the selector that asks for emoji presentation; none where it opens with a mark, a joiner or a control, which a terminal draws over its neighbour or not at all; one otherwise. A tab is the caller's, since it pads as a tab.
fn columns(cluster: &str) -> usize {
    let wide = cluster.chars().any(|scalar| {
        matches!(
            east_asian_width(scalar),
            EastAsianWidth::W | EastAsianWidth::F
        ) || is_emoji_presentation(scalar)
            || scalar == '\u{FE0F}'
    });
    let opening = cluster.chars().next().map(grapheme_break);

    match (wide, opening) {
        (true, _) => 2,
        (false, Some(GraphemeBreak::Extend | GraphemeBreak::Zwj | GraphemeBreak::Control)) => 0,
        _ => 1,
    }
}

/// What a pane draws in the place of `scalar`, one a terminal would obey where it stands rather than show: a control character as its picture among Unicode's Control Pictures, and one Unicode draws no picture of, or one that turns the direction of what follows it, as the replacement character. `None` for a scalar drawn as itself, the tab among them, which is laid out and shown.
fn stand_in(scalar: char) -> Option<char> {
    match scalar {
        '\t' => None,
        '\0'..='\u{1F}' => char::from_u32(0x2400 + u32::from(scalar)),
        '\u{7F}' => Some('\u{2421}'),
        '\u{80}'..='\u{9F}' | '\u{202A}'..='\u{202E}' | '\u{2066}'..='\u{2069}' => {
            Some(char::REPLACEMENT_CHARACTER)
        }
        _ => None,
    }
}

/// `text` as a pane draws it, and a line of a transcript: each scalar as itself, or as what stands in for one a terminal would obey, a line's end among them (`stand_in`).
pub fn drawn(text: &str) -> String {
    text.chars()
        .map(|scalar| stand_in(scalar).unwrap_or(scalar))
        .collect()
}

/// Each grapheme cluster of `text`, in order, with the columns a terminal draws it in, by the rule a caret is padded by: what a line laid out on a terminal is measured and cut by, at a cluster and never inside one.
pub fn clusters(text: &str) -> impl Iterator<Item = (&str, usize)> {
    graphemes(text).map(|cluster| (cluster, columns(cluster)))
}

/// One unit of input text — its name and its file where it has them, or inline text with neither — always handed out as `Arc<Source>` so every [`Span`] into it shares the one allocation instead of copying or re-reading the text, and so a span can cross a thread. Reference-counted rather than interned: a language server loads a new text on every edit, and a count is what frees the old one once nothing points into it.
///
/// **A name is stored and a file is not.** What a source is named ([`SourceName`]) is what everything stored, recorded or keyed beyond one process holds, so a stored unit is the same bytes wherever its package stands. The file is where this process found the text, a path of this machine: it is resolved where a source is read, or restored for a unit whose package stands on the machine, and nothing archives it.
#[curios_archive::archived]
pub struct Source {
    /// What the source is named by its package, where a unit read it for one, or [`SourceName::stdin`].
    name: Option<SourceName>,
    /// The file the text was read from or stands in for, within this process.
    #[archived_skip]
    file: Option<PathBuf>,
    text: String,
    /// The byte offset each line begins at, found the first time a place in the text is named or a report quotes it, so that naming a place is a search rather than a count of every line before it. Never stored, being read off `text`.
    #[archived_skip]
    lines: OnceLock<Box<[usize]>>,
    /// The one spelling two paths to `file` share ([`identity`]), found the first time anything asks, so that telling this source's file from another's spells it once however often it is asked. Never stored, being read off `file`.
    #[archived_skip]
    identity: OnceLock<Option<PathBuf>>,
}

/// The one spelling two paths to a file share: canonical when the file exists, and the canonical parent joined with the file name when it does not — so a document an editor has not saved yet still meets the `mod` declaration that will read it. A bare name's parent is the empty path, which spells the current directory and canonicalizes only when asked as one.
pub fn identity(path: &Path) -> PathBuf {
    if let Ok(canonical) = path.canonicalize() {
        return canonical;
    }

    match (path.parent(), path.file_name()) {
        (Some(parent), Some(name)) => match parent.as_os_str().is_empty() {
            true => Path::new("."),
            false => parent,
        }
        .canonicalize()
        .map(|parent| parent.join(name))
        .unwrap_or_else(|_| path.to_path_buf()),
        _ => path.to_path_buf(),
    }
}

/// A source prints as what it is, its name, its file and its text: what it has found of them since it was made, its line starts and its file's one spelling, is no part of it, so two sources of one text print alike whichever has been asked more.
impl fmt::Debug for Source {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("Source")
            .field("name", &self.name)
            .field("file", &self.file)
            .field("text", &self.text)
            .finish_non_exhaustive()
    }
}

impl Source {
    /// The source `text` is, named `name` where it was read for a package and read from `file` where a file holds it: what each constructor below hands out shared.
    pub fn of(name: Option<SourceName>, file: Option<PathBuf>, text: impl Into<String>) -> Self {
        Self {
            name,
            file,
            text: text.into(),
            lines: OnceLock::new(),
            identity: OnceLock::new(),
        }
    }

    fn new(file: impl Into<PathBuf>, text: impl Into<String>) -> Arc<Self> {
        Arc::new(Self::of(None, Some(file.into()), text))
    }

    /// A source with no backing file — embedded or test input handed to a parser as a bare string. Its diagnostics close on the line and the column alone.
    pub fn inline(text: impl Into<String>) -> Arc<Self> {
        Arc::new(Self::of(None, None, text))
    }

    /// A source whose text arrived with a name but no file — the program handed to the compiler on standard input. Diagnostics name it in the place a report closes on, `<stdin>:line:column`, which is the whole point: text that never touched the disk still has line numbers worth naming, and [`inline`](Self::inline) drops them.
    pub fn named(name: SourceName, text: impl Into<String>) -> Arc<Self> {
        Arc::new(Self::of(Some(name), None, text))
    }

    /// Text standing in for the file at `file` — an editor's unsaved buffer, consulted where the file would have been read, or what a path that is no file gave. Diagnostics name the file exactly as they would had it been read, because to everything downstream it was.
    pub fn held(file: impl Into<PathBuf>, text: impl Into<String>) -> Arc<Self> {
        Self::new(file, text)
    }

    /// Loads the file at `file` as a source, keeping the file so a diagnostic can close on the place, `file:line:column`.
    pub fn read(file: impl Into<PathBuf>) -> io::Result<Arc<Self>> {
        let file = file.into();
        let text = read_text(&file)?;

        Ok(Self::new(file, text))
    }

    /// This source, held as the text of `file`: what a source restored for a unit is given, its name resolved where the unit's package stands.
    pub fn with_file(self, file: Option<PathBuf>) -> Self {
        Self {
            file,
            identity: OnceLock::new(),
            ..self
        }
    }

    /// What the source is named: by the package a unit read it for, or as the text read from standard input; `None` for a source read for no package.
    pub fn name(&self) -> Option<&SourceName> {
        self.name.as_ref()
    }

    /// The file the text was read from or stands in for, within this process; `None` for text no file holds, a source restored with no package standing on the machine among them.
    pub fn file(&self) -> Option<&Path> {
        self.file.as_deref()
    }

    /// The one spelling two paths to this source's file share ([`identity`]), spelled the first time it is asked for and kept; `None` for text no file holds.
    pub fn identity(&self) -> Option<&Path> {
        self.identity
            .get_or_init(|| self.file.as_deref().map(identity))
            .as_deref()
    }

    /// The text, which every [`Span`] into this source indexes by byte offset.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// The byte offset of the 1-based `line` and `column`, the coordinate [`Span::line_column`] names a place by, so a place a diagnostic prints is one that can be asked about: columns count Unicode scalar values, and the column past a line's last is its end. `None` for a place the text does not hold.
    pub fn offset_of(&self, line: usize, column: usize) -> Option<usize> {
        let start = *self.line_starts().get(line.checked_sub(1)?)?;
        let written = self.text[start..].split('\n').next().unwrap_or_default();
        let within = column.checked_sub(1)?;

        match written.char_indices().nth(within) {
            Some((offset, _)) => Some(start + offset),
            None => (within == written.chars().count()).then_some(start + written.len()),
        }
    }

    /// The line `offset` stands on, counted from zero, and the byte offset that line begins at.
    pub fn line_of(&self, offset: usize) -> (usize, usize) {
        let starts = self.line_starts();
        let line = starts.partition_point(|start| *start <= offset) - 1;

        (line, starts[line])
    }

    /// The byte offset line `line`, counted from zero, ends at: its line break's, or the text's end for the last.
    pub fn line_end(&self, line: usize) -> usize {
        self.line_starts()
            .get(line + 1)
            .map_or(self.text.len(), |next| next - 1)
    }

    fn line_starts(&self) -> &[usize] {
        self.lines.get_or_init(|| {
            iter::once(0)
                .chain(self.text.match_indices('\n').map(|(at, _)| at + 1))
                .collect()
        })
    }
}

/// A half-open byte range `[start, end)` into a shared [`Source`] — how every pipeline stage points a diagnostic back at the text that caused it. Equality and hashing identify the source by pointer rather than content, so spans from separately loaded sources never alias even when their texts match, and hashing never walks the text.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Span {
    pub source: Arc<Source>,
    pub start: usize,
    pub end: usize,
}

impl Span {
    /// The span of `source` from byte `start` to byte `end`.
    pub fn new(source: Arc<Source>, start: usize, end: usize) -> Self {
        Self { source, start, end }
    }

    /// The 1-based line and column of the span's start — the coordinate a diagnostic names a location by. Columns count Unicode scalar values on the line, where [`Span::pane`] pads its marks by the columns a terminal draws: after `日本 ` a place is column 4 and its mark five columns along.
    pub fn line_column(&self) -> (usize, usize) {
        let (line, line_start) = self.source.line_of(self.start);
        let column = 1 + self.source.text[line_start..self.start].chars().count();

        (line + 1, column)
    }

    /// The pane of the reader's code a report shows for the span: the line it starts on and the marks beneath what it covers of that line, each column counted as a terminal draws it.
    ///
    /// **The line is as written but for what a terminal would obey.** A control character is drawn as what stands in for it (`stand_in`), one column wide, so no text a report quotes clears the reader's terminal, colours the report or reorders the line it is shown on. A carriage return before the line's break is a part of the break and is not drawn.
    ///
    /// **A line past [`MAX_LINE_WIDTH`] is quoted as a window around the span's start**, [`MAX_LINE_WIDTH`] scalars of it with `…` where it is cut, so a report costs what it shows rather than its line.
    pub fn pane(&self) -> Pane {
        let source = &self.source.text;
        let start = self.start;
        let end = self.end;

        let (line, line_start) = self.source.line_of(start);
        let line_end = self.source.line_end(line);
        let line_end = match source[line_start..line_end].ends_with('\r') {
            true => (line_end - 1).max(start),
            false => line_end,
        };
        let (shown_start, shown_end) = window(source, line_start, line_end, start);
        let (opening, closing) = (
            if shown_start > line_start { "…" } else { "" },
            if shown_end < line_end { "…" } else { "" },
        );

        let width: usize = graphemes(&drawn(&source[start..end.clamp(start, shown_end)]))
            .map(|cluster| match cluster {
                "\t" => 1,
                _ => columns(cluster),
            })
            .sum();

        // A cluster pads as the columns it takes, and a tab pads as a tab: the line above is printed with its tabs, so padding a tab with a space would put the mark one column along where the text moves eight, and every tab-indented line would report a mark short of what it marks.
        let indent: String = iter::once(" ".repeat(opening.chars().count()))
            .chain(
                graphemes(&drawn(&source[shown_start..start])).map(|cluster| match cluster {
                    "\t" => "\t".to_string(),
                    _ => " ".repeat(columns(cluster)),
                }),
            )
            .collect();

        Pane {
            number: line + 1,
            line: format!(
                "{opening}{}{closing}",
                drawn(&source[shown_start..shown_end])
            ),
            indent,
            marks: "^".repeat(width.max(1)),
        }
    }

    /// Where the span begins, as a reader of `style` is told it ([`Location::place`]).
    pub fn place(&self, style: &Style) -> String {
        self.location().place(style)
    }

    /// Where the span begins, apart from the text it is a span of ([`Location`]).
    pub fn location(&self) -> Location {
        let (line, column) = self.line_column();

        Location {
            name: self.source.name.clone(),
            file: self.source.file.clone(),
            line,
            column,
        }
    }
}

/// Where a place of a text stands, apart from the text: the source's name, the file that holds it on this machine, and the line and the column, each counted from one. What a place is written from ([`Span::place`]), and what a record that outlives its text keeps of one: a filed test program keeps where each of its tests is written. Its file is left out where it is stored, as a source's is, a path of one machine, and found again by its name where it is restored.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Location {
    pub name: Option<SourceName>,
    #[archived_skip]
    pub file: Option<PathBuf>,
    pub line: usize,
    pub column: usize,
}

impl Location {
    /// The place as a reader of `style` is told it: the file, spelled from where they stand, then the line and the column, the one token a terminal opens; the source's name in the file's place where no file on the machine holds the text, written as it is held, since it is no path of the reader's; the line and the column alone for text that has neither.
    pub fn place(&self, style: &Style) -> String {
        let (line, column) = (self.line, self.column);

        match (&self.file, &self.name) {
            (Some(file), _) => format!("{}:{line}:{column}", style.spelled(file)),
            (None, Some(name)) => format!("{name}:{line}:{column}"),
            (None, None) => format!("{line}:{column}"),
        }
    }
}

/// One pane of the reader's code, as a report shows it: the number of its line, the line as it is drawn, and the marks beneath it with the padding that stands them under what they mark.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Pane {
    pub number: usize,
    pub line: String,
    pub indent: String,
    pub marks: String,
}

/// The part of the line from `line_start` to `line_end` a report quotes around `at`, as byte offsets: the whole line where it holds no more than [`MAX_LINE_WIDTH`] scalars, and otherwise [`MAX_LINE_WIDTH`] of them with a third before `at`, moved back from the line's end where fewer stand after it. Each bound is found by walking at most [`MAX_LINE_WIDTH`] scalars from `at`, so quoting a long line costs the window and not the line.
fn window(text: &str, line_start: usize, line_end: usize, at: usize) -> (usize, usize) {
    let line = &text[line_start..line_end];
    if line.len() <= MAX_LINE_WIDTH || line.chars().count() <= MAX_LINE_WIDTH {
        return (line_start, line_end);
    }
    let back = |from: usize, scalars: usize| {
        text[line_start..from]
            .char_indices()
            .rev()
            .nth(scalars - 1)
            .map_or(line_start, |(offset, _)| line_start + offset)
    };
    let left = back(at, MAX_LINE_WIDTH / 3);
    match text[left..line_end].char_indices().nth(MAX_LINE_WIDTH) {
        Some((offset, _)) => (left, left + offset),
        None => (back(line_end, MAX_LINE_WIDTH), line_end),
    }
}

/// A diagnostic as data: the message, and the span it is about when it is about one. Every stage's error renders through this — [`Report::rendered`] is the one shape a Curios diagnostic has — so a consumer that wants the location gets it as a span rather than by parsing the place back out of the text. The message is text rather than the stage's own error, deliberately: a report is what a stage *said*, and it survives the crate boundary that the error, with its terms and spellings, does not.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Report {
    /// What the report is about, which its last line names, where it is about anything a reader can be pointed at.
    pub about: Option<About>,
    /// The kind of thing reported, as a tag: a few words that name it wherever it is met, and nothing of the program it is met in.
    pub headline: String,
    /// What is reported of this program, a fact each, in the order they are said: what stands here, then what it is held to, then the way out. A fact too wide for a line runs over several, each after its first indented as the fact writes it.
    pub facts: Vec<String>,
    /// Each further place the report is about, in the order it says them — see [`Note`].
    pub notes: Vec<Note>,
    /// Each command that is a way out, as its reader types it.
    pub tries: Vec<String>,
}

/// What a report is about: a place in a text, shown with its line; a file or a directory as a whole, spelled from where its reader stands; or a thing by its own name, standard input among them.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum About {
    Place(Span),
    Path(#[archived_with(PathText)] PathBuf),
    Named(String),
}

/// A piece of a program a report shows — a term, a name, a pattern, a label, a value as written — in backticks, wherever it stands in a fact, behind a label or inside a sentence: the one rule by which a reader and a tool tell the program's text from the report's words ([A command narrates on one transcript and reports in blocks](../../documentation/design/tooling/a-command-narrates-on-one-transcript-and-reports-in-blocks.md)).
#[derive(Debug, Clone, Copy)]
pub struct Code<T>(pub T);

impl<T: fmt::Display> fmt::Display for Code<T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "`{}`", self.0)
    }
}

/// What the system said of an operation it refused, worded as a report words a fact: in lower case, by what went wrong — `no such file or directory`, `permission denied` — the same on every system for the kinds a reader acts on, and otherwise in the system's own words without the `(os error 2)` its number adds, which no reader has a use for.
#[derive(Debug, Clone, Copy)]
pub struct OsError<'a>(pub &'a io::Error);

impl fmt::Display for OsError<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let worded = match self.0.kind() {
            io::ErrorKind::NotFound => "no such file or directory",
            io::ErrorKind::PermissionDenied => "permission denied",
            io::ErrorKind::AlreadyExists => "it already exists",
            io::ErrorKind::IsADirectory => "it is a directory",
            io::ErrorKind::NotADirectory => "a part of its path is not a directory",
            io::ErrorKind::DirectoryNotEmpty => "the directory is not empty",
            io::ErrorKind::ReadOnlyFilesystem => "the file system is read-only",
            io::ErrorKind::StorageFull => "no space is left on the device",
            _ => {
                let said = self.0.to_string();
                let said = match (said.rfind(" (os error "), said.ends_with(')')) {
                    (Some(number), true) => &said[..number],
                    _ => &said,
                };
                let mut letters = said.chars();

                return match letters.next() {
                    Some(first) => {
                        write!(formatter, "{}{}", first.to_lowercase(), letters.as_str())
                    }
                    None => Ok(()),
                };
            }
        };

        formatter.write_str(worded)
    }
}

/// What the system said as it started no thread or no process, worded as [`OsError`] words any other refusal: a limit is told by `WouldBlock`, which of anything else would say to wait, and a want of memory by either of the two. Those two are told over two lines, which a report draws as it draws two facts.
#[derive(Debug, Clone, Copy)]
pub struct Unstarted<'a>(pub &'a io::Error);

impl fmt::Display for Unstarted<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0.kind() {
            io::ErrorKind::WouldBlock | io::ErrorKind::OutOfMemory => {
                formatter.write_str("the system starts no more threads or processes\na limit on them is met, or no memory is left")
            }
            _ => OsError(self.0).fmt(formatter),
        }
    }
}

/// What a report says before it stands anywhere, as whoever says it builds it: a tag, and each fact beneath it. The first line begun is the tag, and every one begun after it a fact, so which is which is how it was built and nothing reads it back out of text.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Said {
    lines: Vec<String>,
}

impl Said {
    /// What is said, in `headline` alone.
    pub fn line(headline: impl Into<String>) -> Self {
        Self {
            lines: vec![headline.into()],
        }
    }

    /// Go on with the line in hand.
    pub fn text(&mut self, text: impl fmt::Display) {
        match self.lines.last_mut() {
            Some(line) => line.push_str(&text.to_string()),
            None => self.lines.push(text.to_string()),
        }
    }

    /// Begin a fact: what is written next stands on a line of its own, beneath what is said.
    pub fn fact(&mut self) {
        // A fact begun before anything is said rests beneath a line that is still to come.
        if self.lines.is_empty() {
            self.lines.push(String::new());
        }
        self.lines.push(String::new());
    }

    /// `fact`, whole, as a fact of its own.
    pub fn stating(&mut self, fact: impl fmt::Display) {
        self.fact();
        self.text(fact);
    }

    /// Everything `other` says, after this: its line as a fact, and its facts after it.
    pub fn extend(&mut self, other: Said) {
        for line in other.lines {
            self.stating(line);
        }
    }

    /// The line, and the facts it rests on.
    pub fn into_parts(self) -> (String, Vec<String>) {
        let mut lines = self.lines.into_iter();

        (lines.next().unwrap_or_default(), lines.collect())
    }
}

impl fmt::Display for Said {
    /// What is said as one text: the line, and each fact on a line beneath it, indented as a detail of it.
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some((line, facts)) = self.lines.split_first() {
            formatter.write_str(line)?;
            for fact in facts {
                write!(formatter, "\n  {}", fact.replace('\n', "\n  "))?;
            }
        }

        Ok(())
    }
}

/// A further place a report is about, with the line that says what stands there: the first declaration of a name declared twice, each other member of a cycle. A report is one thing said, and some things are said about two places; a note is how the second is a span rather than a line number in the message, so a consumer placing a diagnostic can show it and a reader is shown its text.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Note {
    pub span: Span,
    pub message: String,
}

impl Report {
    /// A report about `span` that says `headline`.
    pub fn at(span: Span, headline: impl Into<String>) -> Self {
        Self::of(Some(span), Said::line(headline))
    }

    /// A report about nothing in particular that says `headline`: a manifest, a cabinet, a certifier refusal that names an item rather than a position.
    pub fn unlocated(headline: impl Into<String>) -> Self {
        Self::of(None, Said::line(headline))
    }

    /// A report of what `said` says, about `span` where it is about a place.
    pub fn of(span: Option<Span>, said: Said) -> Self {
        Self::said(span.map(About::Place), said)
    }

    /// A report of what `said` says, about `about`.
    pub fn about(about: About, said: Said) -> Self {
        Self::said(Some(about), said)
    }

    fn said(about: Option<About>, said: Said) -> Self {
        let (headline, facts) = said.into_parts();

        Self {
            about,
            headline,
            facts,
            notes: Vec::new(),
            tries: Vec::new(),
        }
    }

    /// The place in a text the report is about, where it is about one.
    pub fn span(&self) -> Option<&Span> {
        match &self.about {
            Some(About::Place(span)) => Some(span),
            Some(About::Path(_) | About::Named(_)) | None => None,
        }
    }

    /// [`span`](Self::span), to move.
    pub fn span_mut(&mut self) -> Option<&mut Span> {
        match &mut self.about {
            Some(About::Place(span)) => Some(span),
            Some(About::Path(_) | About::Named(_)) | None => None,
        }
    }

    /// This report, with `command` as a way out.
    pub fn trying(mut self, command: impl Into<String>) -> Self {
        self.tries.push(command.into());
        self
    }

    /// This report, resting on `fact` as well.
    pub fn stating(mut self, fact: impl Into<String>) -> Self {
        self.facts.push(fact.into());
        self
    }

    /// What the report says as one text, for whoever shows a diagnostic as a message beside its place: its first line, and each fact on a line beneath it.
    pub fn message(&self) -> String {
        let mut said = Said::line(self.headline.clone());
        for fact in &self.facts {
            said.stating(fact);
        }

        said.to_string()
    }

    /// [`message`](Self::message) for a reader who lists reports by their first line, where a tag alone names nothing of the program: the tag and the first fact on that line, and beneath it, on a line each, every further fact and every command that is a way out, since such a reader is shown the message and no block. A first fact that runs over several lines stays beneath the tag.
    pub fn listed(&self) -> String {
        let (first, rest) = match self.facts.split_first() {
            Some((first, rest)) if !first.contains('\n') => {
                (format!("{}: {first}", self.headline), rest)
            }
            _ => (self.headline.clone(), self.facts.as_slice()),
        };
        let mut said = Said::line(first);
        for fact in rest {
            said.stating(fact);
        }
        for command in &self.tries {
            said.stating(format_args!("try {}", Code(command)));
        }

        said.to_string()
    }

    /// What the report is about, as the line that closes its block names it to a reader of `style`: its place, a file or a directory, or a name. `None` for a report about nothing in particular.
    pub fn closes_on(&self, style: &Style) -> Option<String> {
        self.about.as_ref().map(|about| match about {
            About::Place(span) => span.place(style),
            About::Path(path) => style.spelled(path),
            About::Named(name) => name.clone(),
        })
    }

    /// This report, about `span` as well, where `message` says what stands.
    pub fn noting(mut self, span: Span, message: impl Into<String>) -> Self {
        self.notes.push(Note {
            span,
            message: message.into(),
        });
        self
    }

    /// The report as a reader of `style` sees it, a block: what it says, alone on a line; what that rests on, a line a fact, on a trunk; each further place it is about, its code closed by what stands there; and what it is about, closed by the word of what the report is, `kind`, in brackets: its own place under its code, or a file or a name, which has no code to show; each command that is a way out stands behind `try` on the line above that close.
    ///
    /// ```text
    /// `a` is already declared
    /// │
    /// │  1 │ let a = 1;
    /// │    │     ^
    /// │
    /// ├─ first declared here; lib.crs:1:5
    /// │
    /// │  2 │ let a = 2;
    /// │    │     ^
    /// │
    /// └─ [error] lib.crs:2:5
    /// ```
    ///
    /// **The report's own place is its last line**, so the line a reader's eye ends on, and a terminal opens, is where the report stands; every further place stands before it.
    ///
    /// **The kind stands in brackets**, where every other line a block or a transcript closes joins a label to what it came to with `;`: a kind is no step, and its place no outcome of one, so `format; rewritten` is a step and `[format]` a report.
    ///
    /// **One gutter serves every pane of a report**: each line's number ends in the column the widest ends in, so every pane's code begins in one column. An empty line of the trunk stands above and below a pane, which sets the code apart from what is said of it.
    pub fn rendered(&self, kind: Kind, style: &Style) -> String {
        self.drawn(kind, style, &[])
    }

    /// The report as [`Report::rendered`] draws it, each of `entries` hung on its trunk above its ways out, in place of the code at its own place where there are any: an entry's first line behind a `├─`, and the rest of it on the trunk beneath. What a listing's block holds of the things it lists, each a line of a program as written and none a step that came to anything, so none is joined to an outcome by a `;`.
    pub fn listing(&self, kind: Kind, style: &Style, entries: &[String]) -> String {
        self.drawn(kind, style, entries)
    }

    /// The block [`Report::rendered`] and [`Report::listing`] draw. Every text it writes is drawn as a pane draws its line ([`drawn`]), what it quotes of a program, a manifest or the system among it, so no quoted character is obeyed by the terminal that shows the block, nor read back as one of its own codes by what paints it.
    fn drawn(&self, kind: Kind, style: &Style, entries: &[String]) -> String {
        let trunk = style.dim("│");
        let badge = format!("[{}]", kind.word());
        let badge = match kind.troubled() {
            true => style.troubled(badge),
            false => badge,
        };
        let gutter = self
            .notes
            .iter()
            .map(|note| &note.span)
            .chain(self.span())
            .map(|span| span.pane().number.to_string().len())
            .max()
            .unwrap_or(0);
        let pane = |span: &Span| {
            let Pane {
                number,
                line,
                indent,
                marks,
            } = span.pane();
            let marks = match kind.troubled() {
                true => style.troubled(marks),
                false => marks,
            };

            [
                trunk.clone(),
                format!(
                    "{trunk}  {} {line}",
                    style.dim(format!("{number:>gutter$} │"))
                ),
                format!(
                    "{trunk}  {} {indent}{marks}",
                    style.dim(format!("{:gutter$} │", ""))
                ),
                trunk.clone(),
            ]
        };

        let mut lines = vec![style.bold(drawn(&self.headline))];
        lines.extend(
            self.facts
                .iter()
                .flat_map(|fact| fact.split('\n'))
                .map(|line| format!("{trunk}  {}", drawn(line))),
        );
        for note in &self.notes {
            lines.extend(pane(&note.span));
            lines.push(format!(
                "{} {}; {}",
                style.dim("├─"),
                drawn(&note.message),
                drawn(&note.span.place(style))
            ));
        }
        // The report's own code stands under everything said of it, unless its entries show it already, and each way out between that code and the line that closes the block, so the last thing above the place is what to run.
        if let Some(About::Place(span)) = &self.about
            && kind.quotes_its_place()
            && entries.is_empty()
        {
            lines.extend(pane(span));
        }
        for entry in entries {
            let mut written = entry.split('\n');
            lines.push(format!(
                "{} {}",
                style.dim("├─"),
                drawn(written.next().unwrap_or_default())
            ));
            lines.extend(written.map(|line| format!("{trunk}  {}", drawn(line))));
        }
        lines.extend(
            self.tries
                .iter()
                .map(|command| format!("{} try; {}", style.dim("├─"), drawn(command))),
        );
        let closing = style.dim("└─");
        lines.push(match self.closes_on(style) {
            Some(about) => format!("{closing} {badge} {}", drawn(&about)),
            None => format!("{closing} {badge}"),
        });

        lines.join("\n")
    }

    /// The report as an error a reader standing nowhere, who sees no colour, is shown: what a `Display` that has no reader to ask writes.
    pub fn render(&self) -> String {
        self.rendered(Kind::Error, &Style::plain())
    }

    /// Several reports of one kind rendered in order for a reader of `style`, a blank line between each.
    pub fn rendered_all(reports: &[Report], kind: Kind, style: &Style) -> String {
        reports
            .iter()
            .map(|report| report.rendered(kind, style))
            .collect::<Vec<_>>()
            .join("\n\n")
    }

    /// [`Report::rendered_all`] as errors, for a reader standing nowhere who sees no colour.
    pub fn render_all(reports: &[Report]) -> String {
        Self::rendered_all(reports, Kind::Error, &Style::plain())
    }
}

impl PartialEq for Span {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.source, &other.source)
            && self.start == other.start
            && self.end == other.end
    }
}

impl Eq for Span {}

impl Hash for Span {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (Arc::as_ptr(&self.source) as usize).hash(state);
        self.start.hash(state);
        self.end.hash(state);
    }
}

#[cfg(test)]
mod tests;
