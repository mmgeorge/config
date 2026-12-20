use nightline::{
    Network, ServiceId, Span,
    board::{Board, Notice, control, passenger},
    connections::{Planner, Search},
    feed::{BAY_EXPRESS, HILL_LOCAL, NIGHT_FERRY, import},
    network::{BAY, CTR, ISL},
    policy::Fastest,
    service::Category,
};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let network = Network::regional();
    let services = [
        import(&network, ServiceId(41), Category::Regional, NIGHT_FERRY)?,
        import(&network, ServiceId(76), Category::Regional, HILL_LOCAL)?,
        import(&network, ServiceId(90), Category::Express, BAY_EXPRESS)?,
    ];

    let planner = Planner {
        network: &network,
        policy: Fastest
    };
    let request = Search {
        origin: BAY,
        destination: ISL,
        earliest: "23:00".parse()?,
        maximum_wait: Span(30),
    };

    for journey in planner.search(&services[..], request) {
        println!("N{} → {} ({} changes)", journey.first.service.0, journey.arrival(), journey.changes());
    }

    let mut board = Board::<6>::load(&network, CTR, &services[..]);
    board.update(ServiceId(41), Notice::Delayed(Span(9)));
    let mut public = passenger::Screen(String::new());
    let mut staff = control::Screen {
        output: String::new(),
        accepts: Box::new(|row| !matches!(row.notice, Notice::Scheduled)),
    };
    board.announce(request.earliest, &mut public)?;
    board.announce(request.earliest, &mut staff)?;
    print!("{}{}", public.0, staff.output);
    Ok(())
}
