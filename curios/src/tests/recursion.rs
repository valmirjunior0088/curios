//! Recursion is implicit and found: a definition may mention itself, at the top level and locally, and top-level declarations that need one another are one recursion wherever each is written, which the elaborator finds as it asks for each when it is read.
//!
//! The refusals carry the rule's weight. A type and a definition that need one another are no recursion and are refused by name; a value that reads itself while it is being computed is refused where the erased program is verified, since only there can a read be told from a knot forced by need; and a local binding that names itself must be a plain, typed name — which is what turns the shadowing idiom `let n = n + 1;` into an error that says so, since the new binding is in scope of its own value.

mod cycle;
mod declaration;
mod descent;
mod group;
