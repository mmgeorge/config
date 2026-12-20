using System;
using System.Collections.Generic;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Threading;
using System.Threading.Tasks;

namespace Estuary;

public enum Severity
{
    Normal,
    Watch,
    Flood
}

public readonly record struct Reading(
    string Station,
    DateTimeOffset At,
    decimal Level);

public sealed record Alert(Reading Current, Severity Before, Severity After)
{
    public string Summary => $"{Current.Station} · {Before} → {After} ({Current.Level:F2} m)";
}

public interface IRule<in T>
{
    Severity Classify(T value);
}

public sealed record Limits(decimal Warning, decimal Critical) : IRule<Reading>
{
    public Severity Classify(Reading value) => value.Level switch
    {
        var level when level >= Critical => Severity.Flood,
        var level when level >= Warning => Severity.Watch,
        _ => Severity.Normal
    };
}

public sealed class StationWatch
{
    private readonly Dictionary<string, Reading> latest = new(StringComparer.Ordinal);
    private readonly IRule<Reading> rule;

    public StationWatch(IRule<Reading> rule) => this.rule = rule;

    public event Action<Alert>? Changed;

    public IEnumerable<Reading> Active => latest.Values
        .Where(item => rule.Classify(item) != Severity.Normal)
        .OrderByDescending(item => item.Level)
        .ThenBy(item => item.Station, StringComparer.Ordinal);

    public Alert? Observe(Reading current)
    {
        var before = Severity.Normal;
        if (latest.TryGetValue(current.Station, out var previous))
        {
            if (previous.At >= current.At)
                return null;

            before = rule.Classify(previous);
        }

        latest[current.Station] = current;
        var after = rule.Classify(current);
        if (before == after)
            return null;

        var alert = new Alert(current, before, after);
        Changed?.Invoke(alert);
        return alert;
    }

    public async IAsyncEnumerable<Alert> Follow(
        IAsyncEnumerable<Reading> readings,
        [EnumeratorCancellation] CancellationToken cancellation = default)
    {
        await foreach (var reading in readings.WithCancellation(cancellation))
        {
            if (Observe(reading) is { } alert)
                yield return alert;
        }
    }
}
