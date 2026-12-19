public static class Label
{
    public static string Render(object item) => item switch
    {
        string title when title.Length > 0 => title.Trim(),
        int value => value.ToString(),
        _ => "(none)"
    };
}
