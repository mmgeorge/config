using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;
using System.Threading;
using System.Threading.Tasks;

namespace Estuary;

public readonly record struct Delivery(StationKey Station, Coverage Channel, string Text);

public delegate void DeliveryHandler(in Delivery delivery);

/// <summary>Emit one message per channel subscribed to the alert's priority.</summary>
public sealed class DispatchDesk : IDisposable
{
    private static readonly Coverage[] channels;
    private readonly StationWatch watch;
    private readonly StationDirectory directory;
    private readonly Dictionary<Coverage, Render<Bulletin>> writers = [];
    private DeliveryHandler? listeners;
    private bool disposed;

    static DispatchDesk() => channels = [Coverage.Radio, Coverage.Pager, Coverage.Email];

    public DispatchDesk(StationWatch watch, StationDirectory directory)
    {
        this.watch = watch;
        this.directory = directory;
        watch.Changed += OnChanged;
    }

    public event DeliveryHandler Sent
    {
        add
        {
            ObjectDisposedException.ThrowIf(disposed, this);
            listeners += value;
        }
        remove => listeners -= value;
    }

    public event Action<Alert>? Unrouted;

    public Render<Bulletin> this[Coverage channel]
    {
        get => writers[channel];
        set
        {
            ObjectDisposedException.ThrowIf(disposed, this);
            if (Array.IndexOf(channels, channel) < 0)
                throw new ArgumentException("Choose one channel", nameof(channel));
            writers[channel] = value ?? throw new ArgumentNullException(nameof(value));
        }
    }

    public int Publish(Bulletin bulletin)
    {
        ObjectDisposedException.ThrowIf(disposed, this);
        var (code, contact) = bulletin.Station;
        var sent = 0;
        foreach (var channel in channels)
        {
            if (!contact.Accepts(channel) || !bulletin.Priority.HasFlag(channel)) continue;
            if (!writers.TryGetValue(channel, out var render)) continue;
            Deliver(code, channel, render(bulletin));
            sent++;
        }
        return sent;
    }

    private void Deliver(StationKey code, Coverage channel, string text)
    {
        var delivery = new Delivery(code, channel, text);
        listeners?.Invoke(in delivery);
    }

    private void OnChanged(Alert alert)
    {
        var key = alert.Current.ReadKey<StationKey>();
        if (!directory.TryFind(key, out var station) || Publish(new LevelChange(station, alert)) == 0)
            Unrouted?.Invoke(alert);
    }

    public void Dispose()
    {
        if (disposed) return;
        watch.Changed -= OnChanged;
        listeners = null;
        Unrouted = null;
        disposed = true;
    }
}

public interface IStore<in T>
{
    ValueTask AppendAsync(T item, CancellationToken cancellation = default);
}

public sealed class DeliveryLog<T> : IStore<T>, IAsyncEnumerable<T> where T : notnull
{
    private readonly List<T> entries = [];
    public int Count => entries.Count;

    public ValueTask AppendAsync(T item, CancellationToken cancellation = default)
    {
        cancellation.ThrowIfCancellationRequested();
        entries.Add(item);
        return ValueTask.CompletedTask;
    }

    public async IAsyncEnumerator<T> GetAsyncEnumerator(CancellationToken cancellation = default)
    {
        var end = entries.Count;
        for (var index = 0; index < end; index++)
        {
            cancellation.ThrowIfCancellationRequested();
            yield return entries[index];
            if ((index + 1) % 32 == 0) await Task.Yield();
        }
    }

    public async IAsyncEnumerable<TResult> Select<TResult>(
        Project<T, TResult> project,
        [EnumeratorCancellation] CancellationToken cancellation = default)
    {
        await foreach (var entry in this.WithCancellation(cancellation))
            yield return project(entry);
    }
}

public struct Counts
{
    public int Radio { get; private set; }
    public int Email { get; private set; }
    public int Pager { get; private set; }
    public readonly int Total => Radio + Email + Pager;

    public void Record(in Delivery delivery)
    {
        switch (delivery.Channel)
        {
            case Coverage.Radio: Radio++; break;
            case Coverage.Email: Email++; break;
            case Coverage.Pager: Pager++; break;
            default: throw new ArgumentOutOfRangeException(nameof(delivery));
        }
    }

    public static Counts operator +(Counts left, Counts right) => new()
    {
        Radio = left.Radio + right.Radio,
        Email = left.Email + right.Email,
        Pager = left.Pager + right.Pager
    };

    public static Counts operator checked +(Counts left, Counts right) => new()
    {
        Radio = checked(left.Radio + right.Radio),
        Email = checked(left.Email + right.Email),
        Pager = checked(left.Pager + right.Pager)
    };
}
