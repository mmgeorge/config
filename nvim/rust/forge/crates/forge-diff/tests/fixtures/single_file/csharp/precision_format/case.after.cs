class Ruler
{
    public string Describe(double length, bool metric)
    {
        if (metric) return $"{length:F2} mm";
        return $"{length / 25.4:F1} in";
    }
}
