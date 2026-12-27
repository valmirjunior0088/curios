use {
    super::{ParserState, obtained, shown, standing, unseen},
    curios_common::{Report, Said, Source, Span},
    std::{borrow::Cow, sync::Arc},
};

#[cfg(test)]
mod tests;

/// What a failure the grammar words says, a fact a line in the order a reader is told them: what stands here, then the rule it is held to, then what to write. One statement is a fact alone, so a message of one is written as its text.
///
/// **A constant's facts are borrowed.** Nearly every failure is backtracked and dropped, so one a grammar words from a constant, a text or a list of them, allocates nothing; only facts a failure spells as it is raised are owned.
#[derive(Debug, Clone)]
pub struct Stated(Facts);

#[derive(Debug, Clone)]
enum Facts {
    One(Cow<'static, str>),
    Constant(&'static [&'static str]),
    Spelled(Vec<String>),
}

impl Stated {
    fn facts(&self) -> Vec<&str> {
        match &self.0 {
            Facts::One(fact) => vec![fact],
            Facts::Constant(facts) => facts.to_vec(),
            Facts::Spelled(facts) => facts.iter().map(String::as_str).collect(),
        }
    }
}

impl From<&'static str> for Stated {
    fn from(fact: &'static str) -> Self {
        Self(Facts::One(Cow::Borrowed(fact)))
    }
}

impl From<String> for Stated {
    fn from(fact: String) -> Self {
        Self(Facts::One(Cow::Owned(fact)))
    }
}

impl From<&'static [&'static str]> for Stated {
    fn from(facts: &'static [&'static str]) -> Self {
        Self(Facts::Constant(facts))
    }
}

impl<const N: usize> From<&'static [&'static str; N]> for Stated {
    fn from(facts: &'static [&'static str; N]) -> Self {
        Self(Facts::Constant(facts))
    }
}

impl From<Vec<String>> for Stated {
    fn from(facts: Vec<String>) -> Self {
        Self(Facts::Spelled(facts))
    }
}

/// What a failure says.
///
/// **Rendered where the failure is reported, not where it is raised.** A grammar tries a literal at every position an alternative could begin, and nearly every such failure is backtracked and dropped: one that formatted its message as it was raised would allocate for each. So a missed literal holds the literal and a missed keyword the keyword, and what stood in its place is read off the source when a report asks; a message the grammar wrote is borrowed where it is a constant.
#[derive(Debug, Clone)]
enum Message {
    /// Facts in hand.
    Said(Stated),
    /// A literal that was not there.
    Expected(&'static str),
    /// A literal that was there and must not be.
    Unexpected(&'static str),
    /// A keyword that was not there: another word, or no word at all.
    Keyword(&'static str),
    /// A production none of whose alternatives began.
    Production(&'static str),
}

/// A parse failure: a message about a run of its source, or about a point of it. It also carries its commitment: an error [`commit`](crate::commit) marked aborts [`Parser::or`](crate::Parser::or) and the repetition combinators instead of being backtracked, and every other error backtracks.
///
/// **It is told where its text begins, and weighed by how far its reader had read.** A token that is not there was not read, so its failure weighs where the token was wanted, whatever word stands there. Text a rule refuses was read, so its failure weighs where that text ends. Of two failures the further is told, and of two at one place a refusal, which says what is wrong with what was written, over a token that was not there.
///
/// Outside this crate its fields are private: a report is read through [`ParserError::report`] or [`ParserError::format`], and a caller recovering past the failure reads what it was about through [`ParserError::tagged`] and where it is told through [`ParserError::start`].
#[derive(Debug, Clone)]
pub struct ParserError {
    commitment: Commitment,
    /// Where the text it is about begins.
    start: usize,
    /// Where that text ends: where it begins, for a failure about a point.
    end: usize,
    /// Whether it refuses that text by a rule, having read it.
    refusing: bool,
    message: Message,
    source: Arc<Source>,
    /// What the failure was about, when an alternative said so with [`tagging`](crate::tagging): the declaration whose head it had read. Read by a caller recovering past the failure, to say what was there; nothing else consults it.
    tag: Option<String>,
    /// The form whose close is missing, where the failure is of a close ([`closing`](crate::closing)). Boxed, since nearly every failure has none and is dropped.
    opened: Option<Box<Opened>>,
}

/// A form a failure wanted the close of.
#[derive(Debug, Clone)]
struct Opened {
    /// The word it opens with.
    at: Span,
    /// How its form is closed.
    rule: &'static str,
}

/// What a failure is to the parsers around the one that raised it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Commitment {
    /// A guess: a choice tries its next alternative, and a repetition ends.
    Guess,
    /// The diagnosis ([`commit`](crate::commit)).
    Diagnosis,
    /// The diagnosis of text neither of two readings takes ([`contested`](crate::contested)).
    Contested,
}

impl ParserError {
    /// The failure of what was wanted at `state` and is not there, as the grammar words it.
    pub(crate) fn missed(state: ParserState, message: impl Into<Stated>) -> Self {
        Self::missing(state, Message::Said(message.into()))
    }

    /// The failure of a literal that was not at `state`: the literal expected, and what was obtained in its place as [`obtained`] says it.
    pub(crate) fn expected(state: ParserState, expected: &'static str) -> Self {
        Self::missing(state, Message::Expected(expected))
    }

    /// The failure of a literal that is at `state` and must not be.
    pub(crate) fn unexpected(state: ParserState, unexpected: &'static str) -> Self {
        Self::missing(state, Message::Unexpected(unexpected))
    }

    /// The failure of a keyword that is not the word at `state`: the keyword expected, and what was obtained in its place, as [`obtained`] says it.
    pub(crate) fn keyword(state: ParserState, expected: &'static str) -> Self {
        Self::missing(state, Message::Keyword(expected))
    }

    /// The failure of a production that does not begin at `state`: the production expected, and what was obtained in its place, as [`obtained`] says it.
    pub(crate) fn production(state: ParserState, expected: &'static str) -> Self {
        Self::missing(state, Message::Production(expected))
    }

    /// The failure of what is not at `state`, or the one `state` carries, which read further.
    fn missing(state: ParserState, message: Message) -> Self {
        Self {
            commitment: Commitment::Guess,
            start: state.offset(),
            end: state.offset(),
            refusing: false,
            message,
            source: state.source().clone(),
            tag: None,
            opened: None,
        }
        .weighed(state)
    }

    /// The failure of the text from `start` to `end`, read and not what was wanted there: told about that text, and weighed where it begins, since another reading may take it.
    pub(crate) fn declined(
        source: &Arc<Source>,
        start: usize,
        end: usize,
        message: impl Into<Stated>,
    ) -> Self {
        Self {
            commitment: Commitment::Guess,
            start,
            end,
            refusing: false,
            message: Message::Said(message.into()),
            source: source.clone(),
            tag: None,
            opened: None,
        }
    }

    /// The failure of the text from `start` to `end`, read and refused by a rule.
    pub(crate) fn refused(
        source: &Arc<Source>,
        start: usize,
        end: usize,
        message: impl Into<Stated>,
    ) -> Self {
        Self {
            refusing: true,
            ..Self::declined(source, start, end, message)
        }
    }

    /// Where the failure is told, a byte offset into its source: where the text it is about begins.
    pub fn start(&self) -> usize {
        self.start
    }

    /// How far its reader had read, a byte offset into its source: to the end of the text it refuses, or to where what was wanted is not.
    pub(crate) fn read_to(&self) -> usize {
        match self.refusing {
            true => self.end,
            false => self.start,
        }
    }

    /// Whether nothing was read past `state`: what was wanted there is not there, and nothing is refused.
    pub(crate) fn misses_at(&self, state: &ParserState) -> bool {
        !self.refusing && self.start == state.offset()
    }

    /// Whether a report tells this failure over `earlier`, which came before it: it read further, or refuses where the other missed a token at one place.
    pub(crate) fn outranks(&self, earlier: &Self) -> bool {
        (self.read_to(), self.refusing) > (earlier.read_to(), earlier.refusing)
    }

    /// Of this failure and `other`, which came after it, the one a report tells.
    pub(crate) fn further(self, other: Self) -> Self {
        match other.outranks(&self) {
            true => other,
            false => self,
        }
    }

    /// This failure, raised by a parse that stood at `state`: the one `state` carries in its place, committed and about what this one is, unless this one is told over it.
    #[inline]
    pub(crate) fn weighed(self, state: ParserState) -> Self {
        // Nearly every failure is raised where the state carries none.
        match state.carried() {
            None => self,
            Some(_) => self.weighed_against_carried(state),
        }
    }

    #[cold]
    fn weighed_against_carried(self, state: ParserState) -> Self {
        match state.carried_failure() {
            Some(dropped) if !self.outranks(&dropped) => Self {
                commitment: self.commitment,
                tag: self.tag,
                ..dropped
            },
            Some(_) | None => self,
        }
    }

    /// This failure of a look-ahead begun at `state`: a look-ahead reads nothing, so what it did not find was missed where it began. A committed one is the diagnosis and stands where it is.
    pub(crate) fn unread(self, state: ParserState) -> Self {
        match self.is_committed() {
            true => self,
            false => Self {
                start: state.offset(),
                end: state.offset(),
                refusing: false,
                ..self
            },
        }
    }

    /// What the failure says: that the text is no form of the grammar, and beneath it the facts — see [`Message`].
    ///
    /// A failure whose caret stands at a character its reader cannot see names the character, where what it says does not already: the caret would point at nothing, or at what reads as a blank between two tokens.
    fn said(&self) -> Said {
        let mut said = Said::line("syntax error");
        match &self.message {
            Message::Said(stated) => stated
                .facts()
                .into_iter()
                .for_each(|fact| said.stating(fact)),
            Message::Unexpected(unexpected) => {
                said.stating(format_args!("unexpected: `{unexpected}`"));
            }
            // What stands there first, then what was owed: a reader looks at what they wrote before at what the grammar asks of it, as a type mismatch says `inferred` before `expected`.
            Message::Expected(expected) => {
                said.stating(format_args!("obtained: {}", self.obtained()));
                said.stating(format_args!("expected: `{expected}`"));
            }
            Message::Keyword(expected) => {
                said.stating(format_args!("obtained: {}", self.obtained()));
                said.stating(format_args!("expected: the keyword `{expected}`"));
            }
            Message::Production(expected) => {
                said.stating(format_args!("obtained: {}", self.obtained()));
                said.stating(format_args!("expected: {expected}"));
            }
        }

        if let Some(opened) = &self.opened {
            said.stating(opened.rule);
        }

        if let Some(char) = self.source.text()[self.start..].chars().next()
            && unseen(char)
        {
            let code = shown(char.encode_utf8(&mut [0; 4]));
            if !said.to_string().contains(&code) {
                said.stating(format_args!(
                    "{code} stands here, a character the grammar does not take"
                ));
            }
        }

        said
    }

    /// What stands where the failure is told, as [`obtained`] says it.
    fn obtained(&self) -> String {
        obtained(&self.source.text()[self.start..])
    }

    /// Whether an alternative [`commit`](crate::commit)ted to this failure — the diagnosis, rather than a guess a sibling may still improve on. What [`Parser::or`](crate::Parser::or) and the repetition combinators stop at.
    pub(crate) fn is_committed(&self) -> bool {
        self.commitment != Commitment::Guess
    }

    /// Whether neither of two readings takes the text it is about, so that which was meant is not known — see [`contested`](crate::contested).
    pub fn is_contested(&self) -> bool {
        self.commitment == Commitment::Contested
    }

    pub(crate) fn tag(self, tag: Option<String>) -> Self {
        Self { tag, ..self }
    }

    /// What the failure was about, when an alternative said so — see [`tagging`](crate::tagging).
    pub fn tagged(&self) -> Option<&str> {
        self.tag.as_deref()
    }

    /// This failure as one of the close of the form opened at `at`, closed as `rule` says.
    pub(crate) fn of_close(self, at: Span, rule: &'static str) -> Self {
        Self {
            opened: Some(Box::new(Opened { at, rule })),
            ..self
        }
    }

    pub(crate) fn uncommit(self) -> Self {
        Self {
            commitment: Commitment::Guess,
            ..self
        }
    }

    pub(crate) fn commit(self) -> Self {
        let commitment = match self.commitment {
            Commitment::Guess => Commitment::Diagnosis,
            made => made,
        };

        Self { commitment, ..self }
    }

    pub(crate) fn contest(self) -> Self {
        Self {
            commitment: Commitment::Contested,
            ..self
        }
    }

    pub(crate) fn with_message(self, message: impl Into<Stated>) -> Self {
        Self {
            message: Message::Said(message.into()),
            ..self
        }
    }

    /// The error as data: what it says at the text it is about, which is what the marks of [`format`](Self::format) underline, so a consumer reading the span sees exactly where the rendering does. A missed token's is the one standing in its place, which the report quotes; a failure the grammar worded names its own run of text, or a point, where the parser stopped.
    pub fn report(&self) -> Report {
        let end = match &self.message {
            Message::Said(_) => self.end,
            Message::Expected(_)
            | Message::Unexpected(_)
            | Message::Keyword(_)
            | Message::Production(_) => {
                self.start + standing(&self.source.text()[self.start..]).len()
            }
        };

        let report = Report::of(
            Some(Span::new(self.source.clone(), self.start, end)),
            self.said(),
        );

        match &self.opened {
            Some(opened) => report.noting(opened.at.clone(), "opened here"),
            None => report,
        }
    }

    /// Renders the error for humans: its report as a block, the facts and then the offending line with marks under it — the form the CLI and pipeline surface to the user. [`report`](Self::report) rendered, so the two cannot disagree about where.
    pub fn format(&self) -> String {
        self.report().render()
    }
}
