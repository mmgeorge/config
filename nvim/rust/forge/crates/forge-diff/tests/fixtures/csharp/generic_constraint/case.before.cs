using System.Collections.Generic;

class Lookup<TKey, TValue>
{
    private readonly Dictionary<TKey, TValue> values = new();

    public void Put(TKey key, TValue value) => values[key] = value;
}
