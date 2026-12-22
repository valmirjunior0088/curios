//! Top-level items — erasing one definition into its fragment and binding its name there.
//!
//! An item's name is bound in its fragment's environment, which is what the item hands on of itself: how each name it declares is bound is all another item's erasure reads of it. The Core context holds every item's definition before any is erased, so nothing here writes one.

use {
    super::{Eraser, Outcome},
    crate::Error,
    curios_cert::Reader,
};

impl Eraser<'_> {
    /// Erase one top-level definition as the fragment's item, and bind its name.
    pub fn erase_definition(
        &mut self,
        context: &mut Reader,
        definition: &curios_core::Definition,
    ) -> Result<(), Error> {
        self.erase_binding(
            context,
            definition.name,
            &definition.type_,
            &definition.body,
        )
    }

    /// Bind `name`, of `type_`, to what `body` erases to: the one door a definition and a made name are both bound through, since neither reads any more of what it is.
    pub fn erase_binding(
        &mut self,
        context: &mut Reader,
        name: curios_core::Global,
        type_: &curios_core::Term,
        body: &curios_core::Term,
    ) -> Result<(), Error> {
        let symbol = name.faithful().to_string();
        // A function's body runs where it is called, so writing one computes nothing and it is kept whatever it returns, its body the stand-in where that is a proof or a type. Any other item is a value computed at initialization, which makes it a kept slot as a local binding is: a proof or a type is bound to its stand-in, and a lemma applied at the top level does not run before the program does.
        // Every function the binding's erasure mints is one of the declaration's, a witness's of none, since no path names it.
        let declaring = curios_anf::Declaring::of(name.qualifier().copied());
        let (outcome, _) = self.minting(Some(declaring), |lowering| {
            lowering.with_owner(symbol.clone(), |lowering| match &**body {
                curios_core::Subterm::Func(_) => lowering.walk(context, body, type_, Some(&symbol)),
                _ => lowering.kept_operand(context, body, type_, Some(&symbol)),
            })
        });
        let outcome = outcome?;
        let atom = match outcome {
            Outcome::Emitted(atom) => atom,
            // A diverging initializer (a vacuous elimination) has no result operand; give it the computed-member encoding — a value whose init block seals with the divergence terminator — so a read of it traps: a top-level value is computed where it is first read.
            Outcome::Diverged(terminator) => {
                let value = self.builder.value(Some(name.faithful().to_string()));
                self.builder.open_block();
                let block = self.builder.seal_block(terminator);
                let group = self.builder.rec_group(vec![], vec![(value, block)]);
                self.builder.let_rec(group);
                curios_anf::Atom::Value(value)
            }
        };
        self.environment.bind(name, atom);

        Ok(())
    }
}
