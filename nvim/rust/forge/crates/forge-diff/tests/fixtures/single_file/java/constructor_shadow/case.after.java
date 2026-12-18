class Booking {
    private final String contact;

    Booking(String email) {
        this.contact = email.trim();
    }

    String contact() { return contact; }
}
