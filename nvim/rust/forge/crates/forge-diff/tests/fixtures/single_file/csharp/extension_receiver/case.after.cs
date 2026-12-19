public static class TimeLabels
{
    public static string Short(this int minutes) => $"{minutes}m";
    public static string Optional(this int? minutes) =>
        minutes.HasValue ? minutes.Value.Short() : "unknown";

    public static string Duration(int? estimate) => estimate.Optional();
}
