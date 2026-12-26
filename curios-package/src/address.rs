//! Where a delivery is fetched from, as a row spells it: what a transport and a manifest are given of it, and what a reader is shown.

#[cfg(test)]
mod tests;

use std::{borrow::Cow, fmt, ops::Range};

/// Where a row says its delivery is fetched from.
///
/// **What signs its reader in is handed on and never shown.** An address may state a name, a password or a token ahead of its `@`, or a token after its `?`, and what a command prints is kept, by a build's log above all. So an address prints without it, wherever it is printed, and [`written`](Self::written) is what a transport is given.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Address(String);

impl Address {
    /// The address as its row spells it, what signs its reader in with it.
    pub fn written(&self) -> &str {
        &self.0
    }

    /// Whether its text names one of `schemes`, whatever a transport's configuration makes of it.
    pub fn asked_over(&self, schemes: &[&str]) -> bool {
        self.0.split_once("://").is_some_and(|(scheme, _)| {
            schemes
                .iter()
                .any(|known| scheme.eq_ignore_ascii_case(known))
        })
    }
}

impl From<&str> for Address {
    fn from(written: &str) -> Self {
        Self(written.to_string())
    }
}

impl From<String> for Address {
    fn from(written: String) -> Self {
        Self(written)
    }
}

/// The address without what signs its reader in: nothing of what stands ahead of its `@`, and `…` for what follows its `?`.
impl fmt::Display for Address {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut from = 0;
        for secret in signing(&self.0) {
            formatter.write_str(&self.0[from..secret.start])?;
            from = secret.end;
            match self.0[from..].starts_with('@') {
                true => from += 1,
                false => formatter.write_str("…")?,
            }
        }

        formatter.write_str(&self.0[from..])
    }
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
        let before = text[..at].trim_end_matches(|scalar: char| {
            scalar.is_ascii_alphanumeric() || "+-.".contains(scalar)
        });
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
