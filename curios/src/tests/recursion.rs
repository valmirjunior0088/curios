//! Recursion is implicit and found: a declaration may mention itself, and declarations that need one another are one recursion wherever each is written, which the elaborator finds as it asks for each when it is read.
//!
//! The refusals carry the rule's weight. A type and a definition that need one another are no recursion and are refused by name; a value that reads itself while it is being computed is refused where the erased program is verified, since only there can a read be told from a knot forced by need; and a `let` in a block whose value names it is refused, since only a declaration recurses, `let n = n + 1;` among them.

mod cycle;
mod declaration;
mod descent;
mod group;
mod second_match;
