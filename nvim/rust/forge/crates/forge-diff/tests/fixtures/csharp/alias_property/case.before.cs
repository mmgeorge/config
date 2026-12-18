using System.Text.Json.Serialization;

public record Location
{
    [JsonPropertyName("zone")]
    public required string Zone { get; init; }
    public required string City { get; init; }

    public string Path => $"{Zone}/{City}";
}
