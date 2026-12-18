//! Publish a passenger bulletin and an internal copy from the same incident.
mod delivery;
mod layout;
mod message;

use delivery::{Dispatch, MemoryQueue, Route};
use layout::{Format, Layout};
use message::{Audience, Bulletin};
use nightline::network::{BAY, CTR, HBR};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let notice = Bulletin::builder("Evening ferry connection")
        .starts_at("22:45".parse()?)
        .expires_at("24:20".parse()?)
        .audience(Audience::Passengers)
        .stations([BAY, CTR, HBR])
        .paragraph("The last ferry now departs from berth 4.")
        .paragraph("Show your rail ticket at the north gate.")
        .build()?;

    let mut layout = Layout::default();
    let board = layout
        .heading("Ferry desk")
        .format(Format::Platform)
        .build(&notice);

    let archive = layout
        .format(Format::Archive)
        .show_expiry(true)
        .build(&notice);

    let mut queue = MemoryQueue::default();
    let passenger = Dispatch::builder()
        .route(Route::Station(HBR))
        .priority(2)
        .body(board)
        .build();
    let internal = Dispatch::builder()
        .body(archive)
        .route(Route::Archive)
        .build();

    queue.submit(passenger)?;
    queue.submit(internal)?;
    for item in queue.pending() {
        println!("{}\n{}", item.route(), item.body());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use message::BuildError;

    #[test]
    fn passengers_need_a_station() {
        let result = Bulletin::builder("Late ferry")
            .paragraph("Use berth 4.")
            .audience(Audience::Passengers)
            .build();
        assert_eq!(result.unwrap_err(), BuildError::NoStations);
    }

    #[test]
    fn changing_the_layout_keeps_the_first_copy_intact() {
        let notice = Bulletin::builder("Crew")
            .paragraph("Meet at the lift.")
            .build()
            .unwrap();
        let mut layout = Layout::default();
        let public = layout.heading("North").build(&notice);
        let staff = layout.heading("South").build(&notice);
        assert!(public.starts_with("North"));
        assert!(staff.starts_with("South"));
    }
}
