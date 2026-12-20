use super::turn::TurnOwner;

pub mod entity;

/// Get the turn and message identity associated with the owning body stream.
pub fn display_address(stream_id: &str) -> Option<(&str, &str)> {
    let item = stream_id.strip_prefix("message:")?;
    let (turn, ordinal) = item.rsplit_once(":message:")?;
    if turn.is_empty() {
        return None;
    }
    ordinal.parse::<std::num::NonZeroUsize>().ok()?;
    Some((turn, item))
}

/// Address one message under its admitted provider turn.
#[derive(Clone, Copy, Debug)]
pub struct MessageOwner<'message> {
    pub turn: TurnOwner<'message>,
    pub item_id: &'message str,
}
