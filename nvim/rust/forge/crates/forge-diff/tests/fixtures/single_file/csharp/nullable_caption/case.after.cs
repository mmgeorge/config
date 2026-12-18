public record Exhibit(string Code, string? Caption)
{
    public string Label()
    {
        var prefix = Code.ToUpperInvariant();
        return prefix + ": " + (Caption ?? "Untitled");
    }
}
