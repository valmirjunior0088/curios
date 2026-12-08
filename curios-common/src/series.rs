//! A list as a report writes one, in English.

#[cfg(test)]
mod tests;

/// `items` as a report lists them, `conjunction` before the last: `a`, `a and b`, `a, b and c`, and nothing of none. A comma stands before the conjunction only where an item holds the conjunction itself, so a list of lists reads as one: `a alone, and b and c as one group`.
pub fn series(items: &[impl AsRef<str>], conjunction: &str) -> String {
    let Some((last, rest)) = items.split_last() else {
        return String::new();
    };
    if rest.is_empty() {
        return last.as_ref().to_string();
    }
    let spaced = format!(" {conjunction} ");
    let comma = match items.iter().any(|item| item.as_ref().contains(&spaced)) {
        true => ",",
        false => "",
    };
    let rest = rest
        .iter()
        .map(AsRef::as_ref)
        .collect::<Vec<_>>()
        .join(", ");

    format!("{rest}{comma}{spaced}{}", last.as_ref())
}
