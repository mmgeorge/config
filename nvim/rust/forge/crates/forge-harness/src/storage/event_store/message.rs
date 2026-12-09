use super::turn::TurnOwner;

pub(super) mod entity;

/// Get the turn and message identity associated with the owning body stream.
pub(super) fn display_address(stream_id: &str) -> Option<(&str, &str)> {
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
pub(super) struct MessageOwner<'message> {
    pub(super) turn: TurnOwner<'message>,
    pub(super) item_id: &'message str,
}
