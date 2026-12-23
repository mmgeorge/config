use forge_buffer::ContractError;

/// Resolve a revisioned source_gap:<direction>:<remaining>:<id> command against
/// its published row before handing it to the owning comparison.
pub fn gap_request(
    input: &forge_buffer::input::DocumentInput,
    block: &forge_buffer::block::BufferBlock,
) -> Result<forge_buffer::block::GapExpansion, ContractError> {
    use forge_buffer::block::{GapDirection, GapExpansion};
    let invalid = ContractError("stale or invalid diff gap");
    let mut fields = input.action.splitn(4, ':');
    if fields.next() != Some("source_gap") || input.block != block.id || input.target.is_some() {
        return Err(invalid);
    }
    let direction = match fields.next() {
        Some("up") => GapDirection::Up,
        Some("down") => GapDirection::Down,
        _ => return Err(invalid),
    };
    let remaining = fields.next().and_then(|count| count.parse::<usize>().ok());
    let id = fields.next();
    let gap = block
        .metadata
        .gaps
        .iter()
        .find(|gap| {
            gap.row == input.position.row
                && Some(gap.id.as_str()) == id
                && Some(gap.remaining) == remaining
                && match direction {
                    GapDirection::Up => gap.up,
                    GapDirection::Down => gap.down,
                }
        })
        .ok_or(invalid)?;
    Ok(GapExpansion {
        id: gap.id.clone(),
        remaining: gap.remaining,
        direction,
    })
}
