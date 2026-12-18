using System.Collections.Generic;
using System.Linq;

class Chart
{
    public IEnumerable<int> Peaks(IEnumerable<int> readings)
    {
        return readings
            .OrderByDescending(n => n)
            .Take(5);
    }
}
