package museum.visits;

import java.time.Clock;
import java.time.ZonedDateTime;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Objects;
import java.util.UUID;

import museum.visits.Visit.Party;
import museum.visits.Visit.Slot;

import static museum.visits.Visit.State.*;

/**
 * A group keeps its place in the queue even when a smaller group would fit first.
 * Each call publishes the requested change and any resulting promotions together.
 */
public final class BookingDesk {
    public record Change(Visit booking, List<Visit> promoted) {
        public Change {
            promoted = List.copyOf(promoted);
        }

        public Change(Visit booking) {
            this(booking, List.of());
        }
    }

    public record Update(long revision, Visit booking) {}

    public static final class Closed extends IllegalStateException {
        private static final long serialVersionUID = 1L;
        private final Slot slot;

        private Closed(Slot slot) {
            super("Reservations closed for " + slot.gallery().label() + " at " + slot.startsAt());
            this.slot = slot;
        }

        public Slot slot() { return slot; }
    }

    private final Clock clock;
    private final Map<Slot, Session> sessions = new LinkedHashMap<>();
    private final Map<UUID, Visit> bookings = new LinkedHashMap<>();
    private final Journal<UUID, Visit> journal;

    public BookingDesk() {
        this(Clock.systemUTC());
    }

    public BookingDesk(Clock clock) {
        this.clock = Objects.requireNonNull(clock);
        this.journal = new Journal<>(clock, Visit::id);
    }

    public Visit reserve(Slot slot, Party party) {
        return reserve(slot, party, new Admission.Standard());
    }

    public synchronized Visit reserve(Slot slot, Party party, Admission price) {
        if (!ZonedDateTime.now(clock).isBefore(slot.startsAt())) throw new Closed(slot);
        var session = sessions.computeIfAbsent(slot, Session::new);
        boolean immediate = session.waiting.isEmpty()
                && session.freeSeats() >= party.size();
        var visit = new Visit(UUID.randomUUID(), slot, party, price, immediate ? CONFIRMED : WAITING);
        if (immediate) {
            session.occupied += party.size();
        } else {
            session.waiting.addLast(visit.id());
        }
        return save(visit);
    }

    public synchronized Change cancel(UUID id) {
        Visit current = find(id);
        Visit cancelled = current.transitionTo(CANCELLED);
        var session = sessions.get(current.slot());
        if (current.state() == WAITING) {
            session.waiting.remove(id);
        } else {
            session.occupied -= current.party().size();
        }
        save(cancelled);
        if (!ZonedDateTime.now(clock).isBefore(current.slot().startsAt())) {
            return new Change(cancelled);
        }
        return new Change(cancelled, session.promote());
    }

    public synchronized Visit admit(UUID id) {
        Visit current = find(id);
        if (!current.slot().admitsAt(ZonedDateTime.now(clock))) {
            throw new IllegalStateException("Outside the admission window");
        }
        return save(current.transitionTo(ADMITTED));
    }

    public synchronized Visit find(UUID id) {
        Visit current = bookings.get(id);
        if (current == null) throw new NoSuchElementException("Unknown reservation " + id);
        return current;
    }

    public synchronized List<Visit> admissionList(Slot slot) {
        return bookings.values().stream()
                .filter(visit -> visit.slot().equals(slot))
                .filter(visit -> visit.state().occupiesSpace())
                .toList();
    }

    public synchronized List<Update> updates(long after) {
        return journal.since(after).stream()
                .map(entry -> new Update(entry.revision(), entry.value()))
                .toList();
    }

    public synchronized List<String> history(UUID id) {
        find(id);
        List<String> lines = new ArrayList<>();
        journal.visit(id, visit -> true, entry -> {
            var state = entry.map(Visit::state);
            lines.add(state.at() + " · " + state.value());
        });
        return List.copyOf(lines);
    }

    private Visit save(Visit visit) {
        journal.append(visit);
        bookings.put(visit.id(), visit);
        return visit;
    }

    private final class Session {
        private final Slot slot;
        private final ArrayDeque<UUID> waiting = new ArrayDeque<>();
        private int occupied;

        Session(Slot slot) { this.slot = slot; }

        int freeSeats() { return slot.gallery().capacity() - occupied; }

        List<Visit> promote() {
            var promoted = new ArrayList<Visit>();
            while (!waiting.isEmpty()) {
                Visit next = find(waiting.getFirst());
                if (next.party().size() > freeSeats()) break;
                waiting.removeFirst();
                occupied += next.party().size();
                promoted.add(save(next.transitionTo(CONFIRMED)));
            }
            return promoted;
        }
    }
}
