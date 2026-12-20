global using StationKey = Estuary.StationCode;
using System;
using System.Collections;
using System.Collections.Generic;
using System.Diagnostics;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Runtime.CompilerServices;

[assembly: CLSCompliant(false)]

namespace Estuary
{
    [Flags]
    public enum Coverage : byte
    {
        None = 0,
        Email = 1,
        Radio = 2,
        Pager = 4,
        All = Email | Radio | Pager
    }

    public interface IStationKey<TSelf> where TSelf : IStationKey<TSelf>
    {
        static abstract TSelf Parse(string text);
        string Value { get; }
    }

    /// <summary>Radio call signs compare by their normalized spelling.</summary>
    [DebuggerDisplay("{Value,nq}")]
    public readonly struct StationCode :
        IStationKey<StationCode>,
        IEquatable<StationCode>,
        IComparable<StationCode>
    {
        private readonly string? value;
        public string Value => value ?? string.Empty;

        private StationCode(string value) => this.value = value;

        public static StationCode Parse(string text)
        {
            ArgumentException.ThrowIfNullOrWhiteSpace(text);
            var code = text.Trim().ToUpperInvariant();
            if (!code.All(c => char.IsAsciiLetterOrDigit(c) || c == '-'))
                throw new FormatException($"Invalid station code {text}");
            return new StationCode(code);
        }

        public int CompareTo(StationCode other) => string.CompareOrdinal(Value, other.Value);
        public bool Equals(StationCode other) => Value == other.Value;
        public override bool Equals(object? obj) => obj is StationCode other && Equals(other);
        public override int GetHashCode() => StringComparer.Ordinal.GetHashCode(Value);
        public override string ToString() => Value;

        public static bool operator ==(StationCode left, StationCode right) => left.Equals(right);
        public static bool operator !=(StationCode left, StationCode right) => !left.Equals(right);
        public static implicit operator string(StationCode code) => code.Value;
        public static explicit operator StationCode(string value) => Parse(value);
    }

    public sealed record Contact(string Name, Coverage Channels)
    {
        public bool Accepts(Coverage channel) => (Channels & channel) != Coverage.None;
    }

    public sealed record Station
    {
        public required StationKey Code { get; init; }
        public required string Name { get; init; }
        public required Contact DutyOfficer { get; init; }
        public string? District { get; init; }
        public TimeZoneInfo TimeZone { get; init; } = TimeZoneInfo.Utc;

        public void Deconstruct(out StationKey code, out Contact contact)
            => (code, contact) = (Code, DutyOfficer);
    }

    public interface ILookupStation<in TKey>
    {
        Station this[TKey key] { get; }

        bool TryFind(TKey key, [NotNullWhen(true)] out Station? station);

        string DisplayName(TKey key) => TryFind(key, out var match)
                ? match.Name
                : "(unregistered)";
    }

    public sealed partial class StationDirectory :
        ILookupStation<StationKey>,
        ILookupStation<string>,
        IReadOnlyCollection<Station>
    {
        private readonly SortedDictionary<StationKey, Station> entries = new();

        public int Count => entries.Count;
        public Station this[StationKey key] => entries[key];
        Station ILookupStation<string>.this[string key] => this[StationKey.Parse(key)];

        public bool TryFind(StationKey key, [NotNullWhen(true)] out Station? station)
            => entries.TryGetValue(key, out station);

        bool ILookupStation<string>.TryFind(string key, [NotNullWhen(true)] out Station? station)
            => TryFind(StationKey.Parse(key), out station);

        public void Register(Station station, [CallerMemberName] string caller = "")
        {
            if (station.Code == default)
                throw new ArgumentException("Station code is required", nameof(station));
            if (!entries.TryAdd(station.Code, station))
                throw new InvalidOperationException($"Duplicate station {station.Code}");
            OnRegistered(station, caller);
        }

        partial void OnRegistered(Station station, string caller);

        public IEnumerator<Station> GetEnumerator() => entries.Values.GetEnumerator();
        IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
    }

    public static class StationExtensions
    {
        public static IEnumerable<Station> ReachedBy(
            this IEnumerable<Station> stations,
            Coverage channel)
        {
            foreach (var station in stations)
                if (station.DutyOfficer.Accepts(channel))
                    yield return station;
        }

        public static TKey ReadKey<TKey>(this Reading reading)
            where TKey : struct, IStationKey<TKey> => TKey.Parse(reading.Station);
    }
}
