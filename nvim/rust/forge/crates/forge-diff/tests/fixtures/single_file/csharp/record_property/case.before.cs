public record Ticket(string Title, int Count)
{
    public Ticket Reserve(int Count)
    {
        return this with { Count = this.Count - Count };
    }
}
