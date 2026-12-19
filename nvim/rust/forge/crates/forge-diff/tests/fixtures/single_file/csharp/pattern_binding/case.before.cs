public static class Label
{
    public static string Render(object item) => item switch
    {
        string value when value.Length > 0 => value.Trim(),
        int value => value.ToString(),
        _ => "(none)"
    };
}
