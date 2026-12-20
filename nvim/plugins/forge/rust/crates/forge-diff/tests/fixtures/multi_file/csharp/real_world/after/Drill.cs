using System;
using System.Collections.Generic;
using System.Globalization;
using System.Threading.Tasks;
using Estuary;

var stations = new StationDirectory();
var officer = new Contact("André", Coverage.Email | Coverage.Radio);
stations.Register(new Station
{
    Code = (StationKey)"N-01",
    Name = "Île du Nord",
    District = "Delta",
    DutyOfficer = officer
});
stations.Register(new Station
{
    Code = (StationKey)"S-02",
    Name = "South Pier",
    District = "Delta",
    DutyOfficer = officer with { Name = "李玲", Channels = Coverage.All }
});

ILookupStation<string> byName = stations;
Console.WriteLine(byName.DisplayName("n-01"));
Console.WriteLine($"{stations.Registrations.Count} stations registered");

var radio = new RadioWriter();
var desk = new DeskWriter(CultureInfo.GetCultureInfo("fr-FR"));
var watch = new StationWatch(new Limits(2.25m, 3.10m));
using var dispatch = new DispatchDesk(watch, stations)
{
    [Coverage.Radio] = radio.Format,
    [Coverage.Email] = desk.Format,
    [Coverage.Pager] = static notice => notice.Heading
};

var outbox = new Queue<Delivery>();
dispatch.Sent += QueueDelivery;
dispatch.Unrouted += alert => Console.Error.WriteLine($"No channel · {alert.Summary}");

var start = new DateTimeOffset(2027, 3, 15, 8, 0, 0, TimeSpan.Zero);
foreach (var notice in stations.CheckIn(start, "Álex"))
    dispatch.Publish(notice);

var input = new[]
{
    "N-01|0|2.04",
    "S-02|0|1.82",
    "N-01|5|2.28",
    "S-02|5|3.29",
    "S-02|3|3.02",
    "N-01|10|2.13"
};
await foreach (var alert in watch.Follow(Play(input, start)))
    Console.WriteLine(alert.Summary);

dispatch.Sent -= QueueDelivery;
var log = new DeliveryLog<Delivery>();
var counts = new Counts();
while (outbox.TryDequeue(out var delivery))
{
    counts.Record(in delivery);
    await log.AppendAsync(delivery);
}

await foreach (var message in log.Select(item => $"{item.Channel} · {item.Text}"))
    Console.WriteLine(message);

Console.WriteLine($"{counts.Total} messages delivered · {counts.Radio} by radio");

void QueueDelivery(in Delivery delivery) => outbox.Enqueue(delivery);

static async IAsyncEnumerable<Reading> Play(IEnumerable<string> lines, DateTimeOffset origin)
{
    foreach (var line in lines)
    {
        yield return RadioPacket.Parse(line, origin);
        await Task.Yield();
    }
}

file static class RadioPacket
{
    public static Reading Parse(string line, DateTimeOffset origin)
    {
        var fields = new Fields(line);
        var station = fields.Read();
        var minutes = int.Parse(fields.Read(), CultureInfo.InvariantCulture);
        var level = decimal.Parse(fields.Read(), CultureInfo.InvariantCulture);
        if (!fields.Complete) throw new FormatException($"Unexpected fields in {line}");
        return new Reading(StationKey.Parse(station.ToString()), origin.AddMinutes(minutes), level);
    }

    private ref struct Fields(ReadOnlySpan<char> line)
    {
        private ReadOnlySpan<char> remaining = line;
        public bool Complete { get; private set; } = false;

        public ReadOnlySpan<char> Read()
        {
            if (Complete) throw new FormatException("Truncated radio packet");
            var delimiter = remaining.IndexOf('|');
            if (delimiter < 0)
            {
                Complete = true;
                return remaining;
            }

            var field = remaining[..delimiter];
            remaining = remaining[(delimiter + 1)..];
            return field;
        }
    }
}
