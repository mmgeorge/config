package museum.visits;

import java.time.Clock;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Locale;

import museum.visits.Visit.*;

public final class OpenDay {
    private OpenDay() {}

    public static void main(String[] args) {
        var zone = ZoneId.of("Europe/Paris");
        var start = ZonedDateTime.of(2027, 6, 19, 14, 0, 0, 0, zone);
        var desk = new BookingDesk(Clock.fixed(start.minusMinutes(5).toInstant(), zone));
        var studio = new Slot(Gallery.STUDIO, start);
        var notices = new VisitorNotices("Front desk · Musée du Parc");
        var preview = VisitorNotices.preview("Open day", "Saturday");

        var teacher = new Guest("Zoë Martin", "zoe@example.org", Locale.FRANCE);
        var member = new Guest("Sam Reyes", "sam@example.org");
        var visitor = new Guest("김민지", "minji@example.org", Locale.KOREA);

        // One seat remains, but a group of two is already waiting.
        var school = desk.reserve(studio, new Party(teacher, 1, 6),
                new Admission.School("École des Pins"));
        var family = desk.reserve(studio, new Party(member, 2, 0, List.of("Step-free access")),
                new Admission.Member("M-408", 1));
        var solo = desk.reserve(studio, new Party(visitor, 1, 0));

        for (var letter : notices.prepareBatch(List.of(school, family, solo))) {
            System.out.println(preview.render(letter));
        }

        var cancellation = desk.cancel(school.id());
        for (var letter : notices.prepareBatch(cancellation.promoted())) {
            System.out.println(preview.render(letter));
        }
        desk.admit(family.id());
        desk.history(family.id()).forEach(System.out::println);

        record Totals(int people, long cents) {
            Totals combine(Totals other) {
                return new Totals(people + other.people, cents + other.cents);
            }
        }

        var totals = desk.admissionList(studio).stream()
                .map(visit -> new Totals(visit.party().size(), visit.totalCents()))
                .reduce(new Totals(0, 0), Totals::combine);
        System.out.printf("%d visitors · %d cents%n", totals.people(), totals.cents());
        System.out.println("Latest revision " + desk.updates(0).getLast().revision());
    }
}
