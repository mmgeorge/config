public record Ticket(string Title, int Seats)
{
    public Ticket Reserve(int Count)
    {
        return this with { Seats = this.Seats - Count };
    }
}
