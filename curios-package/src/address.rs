//! Where a delivery is fetched from, as a row spells it: what a transport and a manifest are given of it, and what a reader is shown.

#[cfg(test)]
mod tests;

use {
    curios_common::Said,
    std::{borrow::Cow, fmt, ops::Range},
};

/// Where a row says its delivery is fetched from: a text that names its protocol, `<scheme>://`.
///
/// **What signs its reader in is handed on and never shown.** An address may state a name, a password or a token ahead of its `@`, or a token after its `?`, and what a command prints is kept, by a build's log above all. So an address prints without it, wherever it is printed, and [`written`](Self::written) is what a transport is given.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Address(String);

impl Address {
    /// The address `written` states, or why it states none.
    ///
    /// **Asked here and nowhere else**, since a manifest's row and a pin's argument each become one, whoever wrote them. The refusal does not quote `written`, which may state a password that nothing marks as one. With no protocol a text means what the program it is handed makes of it: `git` takes `host:path` for a host and `../json` for a directory beside the one it runs in, which is a staging nobody named, and `curl` guesses.
    pub fn parse(written: &str) -> Result<Self, Said> {
        match written.split_once("://") {
            Some((scheme, _))
                if scheme.starts_with(|scalar: char| scalar.is_ascii_alphabetic())
                    && scheme.chars().all(in_a_scheme) =>
            {
                Ok(Self(written.to_string()))
            }
            _ => Err({
                let mut said = Said::line("address with no protocol");
                said.stating("write one, as in `https://example.org/json`");
                said.stating("a file on this machine is `file:///home/me/json`");
                said
            }),
        }
    }

    /// The address as its row spells it, what signs its reader in with it.
    pub fn written(&self) -> &str {
        &self.0
    }

    /// Whether its text names one of `schemes`, whatever a transport's configuration makes of it.
    pub fn asked_over(&self, schemes: &[&str]) -> bool {
        let (scheme, _) = self
            .0
            .split_once("://")
            .expect("an address names its protocol");

        schemes
            .iter()
            .any(|known| scheme.eq_ignore_ascii_case(known))
    }
}

/// The address without what signs its reader in ([`signless`]).
impl fmt::Display for Address {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&signless(&self.0))
    }
}

/// `text`, an address or another value of a row, without what signs a reader in to an address, as `signing` finds it: nothing of what stands ahead of its `@`, and `…` for what follows its `?`.
pub fn signless(text: &str) -> String {
    let mut shown = String::new();
    let mut from = 0;
    for secret in signing(text) {
        shown.push_str(&text[from..secret.start]);
        from = secret.end;
        match text[from..].starts_with('@') {
            true => from += 1,
            false => shown.push('…'),
        }
    }
    shown.push_str(&text[from..]);

    shown
}

/// Whether `scalar` may stand in the name of a scheme.
fn in_a_scheme(scalar: char) -> bool {
    scalar.is_ascii_alphanumeric() || "+-.".contains(scalar)
}

/// `text`, a manifest or what a transport said, with what signs a reader in to an address masked ([`signing`]), byte for byte, so that every place in it stands where it stood.
pub fn masked(text: &str) -> Cow<'_, str> {
    let signed = signing(text);
    if signed.is_empty() {
        return Cow::Borrowed(text);
    }

    let mut masked = text.to_string();
    for secret in signed {
        let mask = "*".repeat(secret.len());
        masked.replace_range(secret, &mask);
    }

    Cow::Owned(masked)
}

/// Where `text` states what signs a reader in to an address: what stands ahead of its host's `@`, a name, a password or a token, and what follows its `?`, where an address handed out for one file carries its token.
///
/// **Whatever its scheme**, as `git` hides one, since a secret has the same two places in each. A host ends at a blank, a `/`, a `?` or a `#`, and at the quote its address was opened by, where one stands right before the scheme: any other quote may be a password's own.
fn signing(text: &str) -> Vec<Range<usize>> {
    let mut signed: Vec<Range<usize>> = Vec::new();
    for (at, separator) in text.match_indices("://") {
        // An address within another's query is hidden with it.
        if signed.last().is_some_and(|secret| at < secret.end) {
            continue;
        }
        let before = text[..at].trim_end_matches(in_a_scheme);
        if before.len() == at {
            continue;
        }
        let quote = before
            .chars()
            .next_back()
            .filter(|scalar| "\"'`".contains(*scalar));
        let from = at + separator.len();
        let until = |ends: &str| {
            text[from..]
                .find(|scalar: char| {
                    scalar.is_whitespace() || Some(scalar) == quote || ends.contains(scalar)
                })
                .map_or(text.len(), |end| from + end)
        };

        if let Some(end) = text[from..until("/?#")].rfind('@') {
            signed.push(from..from + end);
        }
        let end = until("#");
        if let Some(asked) = text[from..end].find('?').map(|asked| from + asked + 1)
            && asked < end
        {
            signed.push(asked..end);
        }
    }

    signed
}
