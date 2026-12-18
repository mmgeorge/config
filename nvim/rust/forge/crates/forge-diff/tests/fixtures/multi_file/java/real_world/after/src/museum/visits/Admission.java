package museum.visits;

import museum.visits.Visit.Party;
import static museum.visits.Visit.requireText;

/** Prices are quoted in euro cents and remain attached to the reservation. */
public sealed interface Admission permits Admission.Standard, Admission.Member, Admission.School {
    long totalCents(Party party);

    default void validate(Party party) {}

    default String description() {
        return switch (this) {
            case Standard ticket -> ticket.label();
            case Member(var card, var guests) when guests > 0 ->
                    "Member · " + card + " (guest allowance " + guests + ")";
            case Member member -> "Member · " + member.card();
            case School school -> "School · " + school.organisation();
        };
    }

    record Standard(String label, long adultCents, long childCents) implements Admission {
        public Standard {
            label = requireText(label, "price category");
            if (adultCents < 0 || childCents < 0) throw new IllegalArgumentException("Negative price");
        }

        public Standard() { this("General admission", 1_400, 600); }

        @Override
        public long totalCents(Party party) {
            long adultTotal = Math.multiplyExact(adultCents, party.adults());
            long childTotal = Math.multiplyExact(childCents, party.children());
            return Math.addExact(adultTotal, childTotal);
        }
    }

    record Member(String card, int guests) implements Admission {
        public Member {
            card = requireText(card, "membership number");
            if (guests < 0) throw new IllegalArgumentException("Negative guest allowance");
        }

        @Override
        public long totalCents(Party party) {
            int additional = Math.max(0, party.adults() - 1 - guests);
            return 1_400L * additional + 600L * party.children();
        }
    }

    record School(String organisation) implements Admission {
        public School {
            organisation = requireText(organisation, "school name");
        }

        @Override
        public void validate(Party party) {
            if (party.children() == 0 || party.children() > 8L * party.adults()) {
                throw new IllegalArgumentException("Provide one adult per eight pupils");
            }
        }

        @Override
        public long totalCents(Party party) {
            return 375L * party.children();
        }
    }
}
