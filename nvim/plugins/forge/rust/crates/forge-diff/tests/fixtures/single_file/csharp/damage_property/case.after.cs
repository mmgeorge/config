class Ring
{
    const int Capacity = 20;

    public int Count { get; private set; }
    public int Remaining => Capacity - Count;
}
