record Tour(String room, int seats) {
    int adults() { return seats / 2; }
    int children() { return seats - adults(); }

    /** Use a compact label on the paper list. */
    @Override
    public String toString() {
        return room + " × " + seats;
    }
}
