use station_macros::{FeedName, operation, station};

#[derive(Clone, Copy, Debug, FeedName)]
#[feed(name = "station.arrivals")]
struct Arrivals<'a, T: Copy> {
    code: &'a str,
    values: &'a [T],
}

#[derive(Debug, FeedName)]
enum Disruption {
    Delay(u16),
    Cancelled,
}

#[inline]
#[operation("arrival decoder")]
fn describe_batch<T: Copy + std::fmt::Debug>(batch: &Arrivals<'_, T>) -> String {
    format!("{} {} {:?}", Arrivals::<T>::FEED_NAME, batch.code, batch.values)
}

#[operation("desk")]
fn announce(disruption: Disruption) {
    let label = Disruption::FEED_NAME;
    match disruption {
        Disruption::Delay(minutes) => println!("{label} · {minutes} min"),
        Disruption::Cancelled => println!("{label} · no service"),
    }
}

fn main() {
    let batch = Arrivals { code: station!("BAY"), values: &[21, 34, 55] };
    println!("{}", describe_batch(&batch));
    announce(Disruption::Delay(6));
    announce(Disruption::Cancelled);
}
