use std::num::ParseIntError;

/// Parse a nonempty depth setting.
fn depth(raw: &str) -> Result<u16, ParseIntError> {
    let parsed = raw.parse::<u16>()?;
    Ok(parsed.min(128))
}
