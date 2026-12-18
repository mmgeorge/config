using System.Text.Json.Serialization;

public record Location
{
    [JsonPropertyName("zone")]
    public required string Region { get; init; }
    public required string City { get; init; }

    public string Path => $"{Region}/{City}";
}
