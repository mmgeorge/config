use nightline::{
    Minute, Network, ServiceId, Span,
    board::{Board, Notice},
    connections::{Planner, Search},
    feed::{HILL_LOCAL, NIGHT_FERRY, Problem, import},
    network::{CTR, PRT, WST},
    policy::{Fastest, StepFree},
    service::Category,
};

#[test]
fn overnight_times_keep_the_service_day() {
    let arrival = "24:19".parse::<Minute>().unwrap();
    let departure = "23:44".parse::<Minute>().unwrap();
    assert_eq!(arrival - departure, Some(Span(35)));
    assert_eq!(arrival.to_string(), "00:19 +1");
    assert_eq!(arrival + Span(24 * 60), None);
}

#[test]
fn malformed_platform_points_to_the_original_row() {
    let network = Network::regional();
    let source = "# start\r\n中央 | 23:40 | 23:44 | zero | open\r\n";
    let error = import(&network, ServiceId(41), Category::Regional, source).unwrap_err();
    assert_eq!(error.line, 2);
    assert!(matches!(error.problem, Problem::InvalidPlatform("zero")));
}

#[test]
fn extra_lift_time_rules_out_a_tight_connection() {
    let network = Network::regional();
    let services = [
        import(&network, ServiceId(76), Category::Regional, HILL_LOCAL).unwrap(),
        import(&network, ServiceId(41), Category::Regional, NIGHT_FERRY).unwrap(),
    ];
    let request = Search {
        origin: WST,
        destination: PRT,
        earliest: "23:00".parse().unwrap(),
        maximum_wait: Span(20),
    };

    let ordinary = Planner { network: &network, policy: Fastest };
    let accessible = Planner {
        network: &network,
        policy: StepFree { inner: Fastest, lift_wait: Span(9) },
    };
    let choices = ordinary.search(&services[..], request);
    assert_eq!(choices.len(), 1);
    assert_eq!(choices[0].first.leave.station, CTR);
    assert!(accessible.search(&services[..], request).is_empty());
}

#[test]
fn cancelled_departures_expire_on_schedule() {
    let network = Network::regional();
    let services = [import(&network, ServiceId(41), Category::Regional, NIGHT_FERRY).unwrap()];
    let mut board = Board::<4>::load(&network, CTR, &services[..]);
    let cancelled = Notice::Cancelled { reason: "Gale warning".into() };
    assert_eq!(board.update(ServiceId(41), cancelled), 1);
    assert_eq!(board.visible("23:44".parse().unwrap()).count(), 1);
    assert_eq!(board.visible("23:45".parse().unwrap()).count(), 0);
}
