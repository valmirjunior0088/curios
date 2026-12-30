//! Quality metavariables: which of `Prop` and `Type` a sort left to inference is, and which sorts a declaration leaves to its caller.
//!
//! A sort's quality is solved by unification where its level is solved by constraints: two sorts compared are one quality or a refusal, since no proposition stands where a type is wanted. A metavariable is solved to `Prop`, to `Type`, to a parameter or to another metavariable, and one nothing decides closes as `Type` where its item has drained what it parked.
//!
//! **A written `Sort` closes as a parameter.** Each `Sort` a declaration writes is a metavariable of its own ([`UniverseSolver::written_quality`]), minted where the declaration's attempt opens, and elaboration checks the declaration with it open: every reader of a sort answers for one not known as it does for one nothing has solved. Where the declaration's levels are finalized, each written quality still open becomes a parameter of the declaration, in the order they were written ([`UniverseSolver::generalize_qualities`]), two that the declaration identified being one. One the declaration solved to `Prop` or to `Type` is no caller's to state, and is refused with what decided it.
//!
//! **A record over two open qualities has one of its own.** A tuple type is a proposition where every field is one and a type where any is not, which over two qualities neither of which is known is neither yet. Its quality is a metavariable kept with its fields' ([`UniverseSolver::joined_quality`]): it is held to what they make as each is solved, and they to `Prop` where it is held to it. One the declaration wrote is refused where two of its fields close as two parameters.

use {
    super::UniverseSolver,
    curios_core::{
        Extent, Quality, QualityMetaId, QualityParam, UniverseConstraintOrigin, WrittenSort,
    },
    std::collections::BTreeSet,
};

/// One quality metavariable: what it was solved to and where, where it was minted, and whether its declaration wrote it.
#[derive(Debug, Clone)]
pub struct QualityMeta {
    pub solution: Option<Quality>,
    /// The term whose check solved it, where conversion was asked about one.
    pub solved_at: Option<Extent>,
    pub origin: Option<UniverseConstraintOrigin>,
    /// Whether the declaration wrote it, as a `Sort`: one that closes as a parameter where nothing of the declaration decides it.
    pub written: bool,
}

/// How many qualities had been minted, and how many solved, where a term began to be read ([`UniverseSolver::quality_mark`]).
#[derive(Debug, Clone, Copy)]
pub struct QualityMark {
    minted: usize,
    solved: usize,
}

/// What a declaration makes of the sorts it writes ([`UniverseSolver::written_sorts`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WrittenSorts {
    /// How many it leaves to its caller, those it holds one counted once.
    pub open: usize,
    /// How many it decides.
    pub decided: usize,
}

/// A `Sort` its declaration wrote and then decided: no caller's to state.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DecidedSort {
    /// What it can only be: `Prop` or `Type`.
    pub sort: Quality,
    /// Where it was written.
    pub written: Option<Extent>,
    /// The term whose check decided it, where one was recorded.
    pub decided: Option<Extent>,
}

/// Where a record type stands whose quality is asked for.
#[derive(Debug, Clone, Copy)]
pub enum RecordAt {
    /// Formed by the declaration's elaboration, at its extent where it has one: refused where it closes over two sorts left to a caller.
    Written(Option<Extent>),
    /// Read, as a type conversion or typing classifies.
    Read,
}

/// A record type over open qualities apart: those of its fields that are no proposition's, and its own.
#[derive(Debug, Clone)]
pub struct QualityJoin {
    fields: BTreeSet<Quality>,
    record: Quality,
    at: RecordAt,
}

/// What a record of `fields` is known to be, none of them `Prop`: `None` where two are open and none is `Type`.
fn known_join(fields: &BTreeSet<Quality>) -> Option<Quality> {
    if fields.contains(&Quality::Type) {
        return Some(Quality::Type);
    }
    let mut fields = fields.iter();
    match (fields.next(), fields.next()) {
        (None, _) => Some(Quality::Prop),
        (Some(only), None) => Some(*only),
        (Some(_), Some(_)) => None,
    }
}

impl UniverseSolver {
    /// Mint the quality of a `Sort` the declaration writes, where it stands: one its elaboration closes as a parameter of the declaration where nothing of the declaration decides it.
    pub fn written_quality(&mut self, written: Option<WrittenSort>) -> Quality {
        let id = QualityMetaId(self.qualities.len());
        self.qualities.push(QualityMeta {
            solution: None,
            solved_at: None,
            origin: written.map(UniverseConstraintOrigin::Written),
            written: true,
        });
        Quality::Meta(id)
    }

    /// Mint the quality of a sort left to inference: an unannotated binder's type's, a match's goal's where nothing expects a type, a parked term's, a sort a use of another declaration states.
    pub fn fresh_quality(&mut self) -> Quality {
        let id = QualityMetaId(self.qualities.len());
        self.qualities.push(QualityMeta {
            solution: None,
            solved_at: None,
            origin: None,
            written: false,
        });
        Quality::Meta(id)
    }

    /// `quality` as far as it is solved: `Prop`, `Type` or a parameter where it states one, and the unsolved metavariable its chain ends in otherwise.
    pub fn quality(&self, quality: Quality) -> Quality {
        let mut quality = quality;
        while let Quality::Meta(meta) = quality {
            match self.qualities.get(meta.0).and_then(|entry| entry.solution) {
                Some(solution) => quality = solution,
                None => break,
            }
        }
        quality
    }

    /// Hold two qualities one: an unsolved one is solved to the other, and two that each state a sort are one where they state the same. Answers whether they are held one. `site` is the term whose check asked, where one did: what a `Sort` this decides is reported with.
    ///
    /// Of two unsolved ones, one the elaboration invented is solved to one the declaration wrote, whichever side each stands on. So every quality held one with a written `Sort` is solved through a written one last, which is where [`UniverseSolver::written_decision`] reads that a term decided it.
    fn hold_one(&mut self, this: Quality, that: Quality, site: Option<Extent>) -> bool {
        let (open, held) = match (self.quality(this), self.quality(that)) {
            (this, that) if this == that => return true,
            (written @ Quality::Meta(this), Quality::Meta(invented))
                if self.qualities[this.0].written && !self.qualities[invented.0].written =>
            {
                (invented, written)
            }
            (Quality::Meta(open), held) | (held, Quality::Meta(open)) => (open, held),
            _ => return false,
        };
        self.qualities[open.0].solution = Some(held);
        self.qualities[open.0].solved_at = site;
        self.quality_log.push(open);

        true
    }

    /// Hold two qualities one, and every record formed over open ones to what its fields then make. Answers whether all of it holds, and solves nothing where it does not.
    pub fn unify_qualities(&mut self, this: Quality, that: Quality, site: Option<Extent>) -> bool {
        let solved = self.quality_log.len();
        let held = self.hold_one(this, that, site)
            && (self.quality_log.len() == solved || self.settle_joins(site));
        if !held {
            self.unsolve_qualities(solved);
        }

        held
    }

    /// Hold each record to what its fields are known to make, and the fields of one held to `Prop` to `Prop`, until nothing more is solved. Answers whether each can be: a record held to `Prop` over a type cannot.
    fn settle_joins(&mut self, site: Option<Extent>) -> bool {
        loop {
            let solved = self.quality_log.len();
            for index in 0..self.quality_joins.len() {
                let join = &self.quality_joins[index];
                let (fields, record) = (self.informative(&join.fields), join.record);
                // A field its record decides is decided where the record was held, and nowhere where no place was recorded: the check that came last settled another field, at a term with nothing in it to change.
                let at = match record {
                    Quality::Meta(held) if self.quality(record).is_ground() => {
                        self.decided_at(held)
                    }
                    _ => site,
                };
                let held = match known_join(&fields) {
                    // A record held to `Type` blames no field for what the whole is: one left to inference may still make it a type, and one whose fields all came to propositions is told where it was held ([`UniverseSolver::propositions_held_to_a_type`]). A `Sort` the declaration wrote is held, since a caller would state it.
                    Some(known)
                        if self.quality(record) == Quality::Type && !self.left_to_caller(known) =>
                    {
                        true
                    }
                    Some(known) => self.hold_one(record, known, at),
                    None if self.quality(record).is_prop() => fields
                        .into_iter()
                        .all(|field| self.hold_one(field, Quality::Prop, at)),
                    None => true,
                };
                if !held {
                    return false;
                }
            }
            if self.quality_log.len() == solved {
                return true;
            }
        }
    }

    /// `fields` as far as each is solved, each once, a proposition's left out.
    fn informative<'q>(&self, fields: impl IntoIterator<Item = &'q Quality>) -> BTreeSet<Quality> {
        fields
            .into_iter()
            .map(|field| self.quality(*field))
            .filter(|field| !field.is_prop())
            .collect()
    }

    /// The quality of a record of `fields` where nothing is to be kept for it: `None` where two are open, and either none is a type's or the declaration wrote the record, which its close may refuse.
    pub fn stated_join(&self, fields: &[Quality], at: RecordAt) -> Option<Quality> {
        let fields = self.informative(fields);
        let open = fields.iter().filter(|field| !field.is_ground()).count();

        (open < 2 || matches!(at, RecordAt::Read))
            .then(|| known_join(&fields))
            .flatten()
    }

    /// The quality of a record of `fields`, kept with them: what they are known to make, and otherwise one of its own, the same for the same fields.
    pub fn joined_quality(&mut self, fields: &[Quality], at: RecordAt) -> Quality {
        let fields = self.informative(fields);
        let met = self
            .quality_joins
            .iter()
            .find(|join| self.informative(&join.fields) == fields)
            .map(|join| join.record);
        let record = match (known_join(&fields), met) {
            (Some(quality), _) | (None, Some(quality)) => quality,
            (None, None) => {
                self.record_qualities += 1;
                self.fresh_quality()
            }
        };
        if met.is_none() || matches!(at, RecordAt::Written(_)) {
            self.quality_joins.push(QualityJoin { fields, record, at });
        }

        self.quality(record)
    }

    /// The first record type over two qualities that closed as two parameters of the declaration, by where it is refused: no one sort is its own. One the declaration wrote is refused at its extent. One only read is refused where its sort was held to one, at the term that held it: held to none, it may be either.
    pub fn open_quality_join(&self) -> Option<Option<Extent>> {
        self.quality_joins.iter().find_map(|join| {
            let site = match join.at {
                RecordAt::Written(site) => site,
                RecordAt::Read => match (join.record, self.quality(join.record)) {
                    (_, Quality::Meta(_)) => return None,
                    (Quality::Meta(record), _) => self.qualities[record.0].solved_at,
                    (_, _) => None,
                },
            };
            let leaves = self.leaves(&join.fields);
            let parameters = leaves
                .iter()
                .filter(|leaf| matches!(leaf, Quality::Param(_)));

            (parameters.count() > 1).then_some(site)
        })
    }

    /// The first record held to `Type` whose fields all came to propositions, by the term that held it there, where one was recorded.
    pub fn propositions_held_to_a_type(&self) -> Option<Option<Extent>> {
        self.quality_joins.iter().find_map(|join| {
            let Quality::Meta(record) = join.record else {
                return None;
            };
            let refused = self.quality(join.record) == Quality::Type
                && self.informative(&join.fields).is_empty();

            refused.then_some(self.qualities[record.0].solved_at)
        })
    }

    /// `fields` as far as each is solved, one that is a record's own open quality read as that record's fields.
    fn leaves(&self, fields: &BTreeSet<Quality>) -> BTreeSet<Quality> {
        let mut pending = self.informative(fields).into_iter().collect::<Vec<_>>();
        let (mut met, mut leaves) = (BTreeSet::new(), BTreeSet::new());
        while let Some(field) = pending.pop() {
            if !met.insert(field) {
                continue;
            }
            let mut inner = self
                .quality_joins
                .iter()
                .filter(|join| !field.is_ground() && self.quality(join.record) == field)
                .peekable();
            match inner.peek() {
                Some(_) => pending.extend(inner.flat_map(|join| self.informative(&join.fields))),
                None => {
                    leaves.insert(field);
                }
            }
        }

        leaves
    }

    /// Whether `quality` is, as far as it is solved, a `Sort` the declaration wrote that nothing decided: the metavariable one is while its declaration is checked, or the parameter it closes as.
    pub fn left_to_caller(&self, quality: Quality) -> bool {
        match self.quality(quality) {
            Quality::Param(_) => true,
            Quality::Meta(open) => self
                .qualities
                .get(open.0)
                .is_some_and(|entry| entry.written),
            Quality::Prop | Quality::Type => false,
        }
    }

    /// What the declaration makes of the sorts it writes, as it stands.
    pub fn written_sorts(&self) -> WrittenSorts {
        let mut sorts = WrittenSorts {
            open: 0,
            decided: 0,
        };
        for (index, entry) in self.qualities.iter().enumerate() {
            if entry.written {
                sorts.open += usize::from(entry.solution.is_none());
                sorts.decided += usize::from(matches!(
                    self.quality(Quality::Meta(QualityMetaId(index))),
                    Quality::Prop | Quality::Type
                ));
            }
        }

        sorts
    }

    /// Every quality metavariable as far as it is solved, by its index: what a walk over a term reads each sort's quality from. One still unsolved is itself, or `Type` where `settled`, which is what a quality nothing decides closes as and what a report shows of one.
    pub fn quality_table(&self, settled: bool) -> Vec<Quality> {
        (0..self.qualities.len())
            .map(
                |index| match self.quality(Quality::Meta(QualityMetaId(index))) {
                    Quality::Meta(_) if settled => Quality::Type,
                    quality => quality,
                },
            )
            .collect()
    }

    /// Solve every quality nothing decided to `Type`: where an item has drained what it parked, a sort left to inference that no proposition was put under is a type's.
    pub fn default_qualities(&mut self) {
        for index in 0..self.qualities.len() {
            if self.qualities[index].solution.is_none() {
                self.qualities[index].solution = Some(Quality::Type);
                self.quality_log.push(QualityMetaId(index));
            }
        }
    }

    /// Close the qualities the declaration wrote: each still open becomes a parameter of the declaration, in the order they were written, two the declaration identified being one. Answers how many parameters that is, or the first written quality the declaration decided.
    ///
    /// A quality the elaboration invented and identified with a written one is the same parameter: the chain is followed to what it ends in, and that is what is solved.
    pub fn generalize_qualities(&mut self) -> Result<usize, DecidedSort> {
        let mut count = 0;
        for index in 0..self.qualities.len() {
            if !self.qualities[index].written {
                continue;
            }
            match self.quality(Quality::Meta(QualityMetaId(index))) {
                Quality::Meta(open) => {
                    self.qualities[open.0].solution = Some(Quality::Param(QualityParam(count)));
                    self.quality_log.push(open);
                    count += 1;
                }
                Quality::Param(_) => {}
                sort @ (Quality::Prop | Quality::Type) => {
                    return Err(DecidedSort {
                        sort,
                        written: self.qualities[index]
                            .origin
                            .as_ref()
                            .and_then(UniverseConstraintOrigin::extent),
                        decided: self.decided_at(QualityMetaId(index)),
                    });
                }
            }
        }

        Ok(count)
    }

    /// Where the chain `meta` is solved through reached `Prop` or `Type`: the site recorded at the link that states one.
    fn decided_at(&self, meta: QualityMetaId) -> Option<Extent> {
        let last = self.last_meta(Quality::Meta(meta))?;
        self.qualities.get(last.0)?.solved_at
    }

    /// The metavariable `quality` is solved through last: the one that states what its chain ends in, or the unsolved one the chain ends in.
    fn last_meta(&self, quality: Quality) -> Option<QualityMetaId> {
        let Quality::Meta(mut last) = quality else {
            return None;
        };
        while let Some(Quality::Meta(next)) =
            self.qualities.get(last.0).and_then(|entry| entry.solution)
        {
            last = next;
        }

        Some(last)
    }

    /// Where a term of the declaration decided `quality`, read as a `Sort` the declaration wrote or a quality held one with it: the term whose check solved it to `Prop` or to `Type`, where one was recorded. `None` where `quality` is no written `Sort` so decided, which is what a refusal reads before it names a sort its reader did not write.
    pub fn written_decision(&self, quality: Quality) -> Option<Option<Extent>> {
        let entry = self.qualities.get(self.last_meta(quality)?.0)?;
        let decided = matches!(entry.solution, Some(Quality::Prop | Quality::Type));

        (entry.written && decided).then_some(entry.solved_at)
    }

    /// Leave unsolved every quality solved since the journal was `len` long: the half of a rollback that is the qualities'.
    pub(super) fn unsolve_qualities(&mut self, len: usize) {
        while self.quality_log.len() > len {
            let meta = self
                .quality_log
                .pop()
                .expect("the journal is longer than its mark");
            self.qualities[meta.0].solution = None;
            self.qualities[meta.0].solved_at = None;
        }
    }

    /// Where the qualities stand as a term begins, for [`UniverseSolver::decides_outside`] to be asked at its end.
    pub fn quality_mark(&self) -> QualityMark {
        QualityMark {
            minted: self.qualities.len(),
            solved: self.quality_log.len(),
        }
    }

    /// Whether a quality minted before `mark` has been solved since: two `Sort`s a signature writes are one parameter or two by it.
    pub fn decides_outside(&self, mark: QualityMark) -> bool {
        self.quality_log
            .iter()
            .skip(mark.solved)
            .any(|solved| solved.0 < mark.minted)
    }

    /// Whether any quality was minted: none is where no sort was left to inference, which is most declarations.
    pub fn has_qualities(&self) -> bool {
        !self.qualities.is_empty()
    }
}
