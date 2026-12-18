class Booking {
    private final String contact;

    Booking(String contact) {
        this.contact = contact.trim();
    }

    String contact() { return contact; }
}
