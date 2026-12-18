// Shared by the station symbol pass and the anomaly filter.
public typealias StationId = uint;

public enum Condition : uint
{
    Normal = 0,
    Watch = 1,
    Flood = 2,
    Missing = 3,
    Rising = 4,
}

public struct Limits
{
    public float watch;
    public float flood;

    public __init(float watch, float flood)
    {
        this.watch = watch;
        this.flood = max(watch, flood);
    }

    public Condition classify(float height)
    {
        if (height >= flood) return Condition.Flood;
        if (height >= watch) return Condition.Watch;
        return Condition.Normal;
    }
}

public struct Observation
{
    public StationId station;
    public float2 position;
    public float height;
    public float previous;
    public uint samples;
    public Limits limits;
}

public extension Observation
{
    public property float rise
    {
        get { return height - previous; }
    }

    public Condition condition()
    {
        if (samples == 0) return Condition.Missing;
        Condition state = limits.classify(height);
        if (state == Condition.Normal && rise > 0.25)
            return Condition.Rising;
        return state;
    }
}

public interface IScale
{
    associatedtype Output;
    Output map(Observation sample);
}

public struct TrendScale : IScale
{
    public typealias Output = float2;

    public float2 map(Observation sample)
    {
        return float2(max(0.0, sample.rise), max(0.0, -sample.rise));
    }
}

public struct HeightScale : IScale
{
    public typealias Output = float;
    public float gain;
    public float offset;

    public float map(Observation sample)
    {
        return clamp(sample.height * gain + offset, 0.0, 1.0);
    }
}

public T.Output project<T : IScale>(T scale, Observation sample)
{
    return scale.map(sample);
}
