record Tour(String room, int seats) {
    /** Use a compact label on the paper list. */
    @Override
    public String toString() {
        return room + " × " + seats;
    }

    int adults() { return seats / 2; }
    int children() { return seats - adults(); }
}
