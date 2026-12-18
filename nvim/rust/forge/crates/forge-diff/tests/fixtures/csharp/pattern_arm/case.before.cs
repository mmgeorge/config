public record Session(bool Open, int Seats)
{
    public string Banner => this switch
    {
        { Seats: 0 } => "Full",
        _ => "Book now"
    };
}
