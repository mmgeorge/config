package museum.visits;

import java.time.Duration;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.UUID;

/** One group entering together on the same ticket. */
public record Visit(
        UUID id,
        Slot slot,
        Party party,
        Admission admission,
        State state
) {
    public enum State {
        WAITING, CONFIRMED, ADMITTED, CANCELLED;

        public boolean occupiesSpace() {
            return this == CONFIRMED || this == ADMITTED;
        }
    }

    public enum Gallery {
        EAST("East Hall", 24),
        WEST("West Hall", 16),
        STUDIO("Atelier des enfants", 8);

        private final String label;
        private final int capacity;

        Gallery(String label, int capacity) {
            this.label = label;
            this.capacity = capacity;
        }

        public String label() { return label; }
        public int capacity() { return capacity; }
    }

    /** All tours run for one hour, starting exactly on the hour. */
    public record Slot(Gallery gallery, ZonedDateTime startsAt) {
        public Slot {
            Objects.requireNonNull(gallery);
            startsAt = startsAt.withZoneSameInstant(java.time.ZoneId.of("Europe/Paris"));
            if (startsAt.getMinute() != 0 || startsAt.getSecond() != 0 || startsAt.getNano() != 0) {
                throw new IllegalArgumentException("Use an hourly tour start");
            }
        }

        public ZonedDateTime endsAt() {
            return startsAt.plusHours(1);
        }

        public boolean admitsAt(ZonedDateTime arrival) {
            var opens = startsAt.minus(Duration.ofMinutes(10));
            return !arrival.isBefore(opens) && arrival.isBefore(endsAt());
        }
    }

    public record Guest(String name, String email, Locale language) {
        public Guest {
            name = requireText(name, "visitor name");
            email = requireText(email, "email address");
            if (!email.contains("@")) throw new IllegalArgumentException("Invalid email address");
            Objects.requireNonNull(language);
        }

        public Guest(String name, String email) {
            this(name, email, Locale.ENGLISH);
        }
    }

    public record Party(Guest contact, int adults, int children, List<String> accessNotes) {
        public Party {
            Objects.requireNonNull(contact);
            if (adults < 1 || children < 0) {
                throw new IllegalArgumentException("Each party needs an accompanying adult");
            }
            Math.addExact(adults, children);
            accessNotes = accessNotes.stream()
                    .map(String::strip)
                    .filter(note -> !note.isEmpty())
                    .distinct()
                    .toList();
        }

        public Party(Guest contact, int adults, int children) {
            this(contact, adults, children, List.of());
        }

        public int size() { return adults + children; }
    }

    public Visit {
        Objects.requireNonNull(id);
        Objects.requireNonNull(admission);
        Objects.requireNonNull(state);
        if (party.size() > slot.gallery().capacity()) {
            throw new IllegalArgumentException("Party is larger than the gallery capacity");
        }
        admission.validate(party);
    }

    public long totalCents() {
        return admission.totalCents(party);
    }

    Visit transitionTo(State next) {
        boolean allowed = switch (state) {
            case WAITING -> next == State.CONFIRMED || next == State.CANCELLED;
            case CONFIRMED -> next == State.ADMITTED || next == State.CANCELLED;
            case ADMITTED, CANCELLED -> false;
        };
        if (!allowed) throw new IllegalStateException(state + " cannot become " + next);
        return new Visit(id, slot, party, admission, next);
    }

    static String requireText(String value, String field) {
        if (value == null || value.isBlank()) throw new IllegalArgumentException("Missing " + field);
        return value.strip();
    }
}
