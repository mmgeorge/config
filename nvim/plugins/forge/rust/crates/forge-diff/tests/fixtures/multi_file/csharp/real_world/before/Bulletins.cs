using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;

namespace Estuary;

[AttributeUsage(AttributeTargets.Class, AllowMultiple = true, Inherited = false)]
public sealed class RouteAttribute(Coverage channel) : Attribute
{
    public Coverage Channel { get; } = channel;
    public string? Region { get; init; }
}

public abstract record Bulletin(Station Station, DateTimeOffset At)
{
    public abstract string Heading { get; }
    public virtual Coverage Priority => Coverage.Email;
    public DateTimeOffset LocalTime => TimeZoneInfo.ConvertTime(At, Station.TimeZone);
}

public sealed record LevelChange(Station Site, Alert Alert)
    : Bulletin(Site, Alert.Current.At)
{
    public override string Heading => $"{Station.Name} · {Alert.Before} → {Alert.After}";

    public override Coverage Priority => Alert switch
    {
        { After: Severity.Flood } => Coverage.All,
        { After: Severity.Watch } => Coverage.Radio | Coverage.Email,
        _ => Coverage.Email
    };
}

public sealed record RollCall(Station Site, DateTimeOffset CheckedAt, string Operator)
    : Bulletin(Site, CheckedAt)
{
    public override string Heading => $"{Station.Name} · checked by {Operator}";
    public override Coverage Priority => Coverage.Radio;
}

public delegate string Render<in T>(T notice) where T : Bulletin;
public delegate TResult Project<in T, out TResult>(T value);

public abstract class BulletinWriter
{
    public const string MissingDistrict = "Unassigned";
    protected internal abstract string FormatTime(DateTimeOffset instant);
    protected virtual string FormatTitle(Bulletin notice) => notice.Heading;

    public virtual string Format(Bulletin notice)
        => $"{FormatTime(notice.LocalTime)} · {FormatTitle(notice)}";

    public string Format(IEnumerable<Bulletin> notices)
        => string.Join(Environment.NewLine, notices.Select(Format));
}

[Route(Coverage.Radio)]
public sealed class RadioWriter : BulletinWriter
{
    protected internal override string FormatTime(DateTimeOffset instant)
        => instant.ToString("HH:mm zzz", CultureInfo.InvariantCulture);

    protected override string FormatTitle(Bulletin notice)
        => $"{notice.Station.Code} / {notice.Heading}";
}

[Route(Coverage.Email, Region = "Delta")]
[Route(Coverage.Pager)]
public sealed class DeskWriter(CultureInfo culture) : BulletinWriter
{
    protected internal override string FormatTime(DateTimeOffset instant)
        => instant.ToString("g", culture);

    public override string Format(Bulletin notice)
    {
        var district = notice.Station.District ?? MissingDistrict;
        var details = notice switch
        {
            LevelChange { Alert: var alert } => alert.Summary,
            RollCall { Operator: var name } => $"Radio check · {name}",
            _ => notice.Heading
        };
        return $"""
            {base.Format(notice)}
            District · {district}
            {details}
            """;
    }
}

public sealed partial class StationDirectory
{
    private readonly List<Registration> registrations = [];
    public readonly record struct Registration(StationKey Code, string Caller);
    public IReadOnlyList<Registration> Registrations => registrations.AsReadOnly();

    partial void OnRegistered(Station station, string caller)
        => registrations.Add(new(station.Code, caller));

    public IEnumerable<RollCall> CheckIn(DateTimeOffset at, string operatorName)
    {
        var stations = from station in this.ReachedBy(Coverage.Radio)
                       orderby station.District, station.Name
                       select new RollCall(station, at, operatorName);
        return stations;
    }
}
