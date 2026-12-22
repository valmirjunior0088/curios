//! What a suite asks of a source that no product does: a unit of one file whose text is in hand, written as a program or as Curios/Core, and one that is a module supplied whole.

use {super::*, curios_parse::ParserError};

impl RootSource {
    /// A unit of one file: `header`, mounted at `prefix` and read for the package of that name whose directory holds it, with `text`, the text read from it, logged as read under the name that package gives it, as an entry's header is (`RootSource::opened`), so a cabinet verifies the unit against its text before anything is lowered, and a record filed for it names the file. A unit read from Curios/Core is lowered by nothing, so nothing else is read; a program's lowering reads the same file again.
    pub fn one_file(prefix: &str, header: &Path, text: &str) -> Self {
        let package = PackageRoot::new(prefix, Self::namespace_of(header));
        let source = Arc::new(Source::of(
            package.name_of(header),
            Some(header.to_path_buf()),
            text,
        ));
        let unit = Self::mounted(
            prefix,
            RootKind::Ordinary,
            header,
            Self::namespace_of(header),
        )
        .reading_for(package);
        unit.reads.borrow_mut().insert(header.to_path_buf(), source);

        unit
    }

    /// A unit of the module `source` holds, supplied at `prefix`: text sits in no directory, so a file-backed `mod` in it is unfound.
    pub fn supplied_module(prefix: &str, source: &Arc<Source>) -> Result<Self, ParserError> {
        let module = Module::parse(source)?;
        let mut unit = Self::supplied();
        unit.insert_root(prefix, RootKind::Ordinary, module);

        Ok(unit)
    }
}
