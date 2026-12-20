package museum.visits;

import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;
import java.math.BigDecimal;
import java.text.NumberFormat;
import java.time.format.DateTimeFormatter;
import java.time.format.FormatStyle;
import java.util.Currency;
import java.util.List;
import java.util.Objects;

public final class VisitorNotices {
    @Target(ElementType.TYPE)
    @Retention(RetentionPolicy.RUNTIME)
    public @interface Template {
        String value();
        int revision() default 1;
    }

    @FunctionalInterface
    public interface Renderer<T> {
        String render(T value);

        default Renderer<T> signed(String signature) {
            return value -> render(value).stripTrailing() + "\n\n" + signature;
        }
    }

    public record Letter(String recipient, String subject, String body) {}

    private abstract static class Message implements Renderer<Visit> {
        abstract String heading(Visit visit);

        protected String summary(Visit visit) {
            var language = visit.party().contact().language();
            var formatter = DateTimeFormatter.ofLocalizedDateTime(FormatStyle.MEDIUM)
                    .withLocale(language);
            return visit.slot().gallery().label() + " · " + formatter.format(visit.slot().startsAt());
        }

        final String subject(Visit visit) {
            var template = getClass().getAnnotation(Template.class);
            return "[%s/%d] %s".formatted(template.value(), template.revision(), heading(visit));
        }
    }

    @Template(value = "ticket", revision = 3)
    private static final class Ticket extends Message {
        @Override
        String heading(Visit visit) { return "Confirmed · " + visit.slot().gallery().label(); }

        @Override
        public String render(Visit visit) {
            return """
                    %s
                    %s · %d visitors
                    Total TTC · %s
                    Present this reference at the entrance: %s
                    """.formatted(summary(visit), visit.admission().description(),
                    visit.party().size(), price(visit),
                    visit.id());
        }

        private String price(Visit visit) {
            var currency = NumberFormat.getCurrencyInstance(visit.party().contact().language());
            currency.setCurrency(Currency.getInstance("EUR"));
            return currency.format(BigDecimal.valueOf(visit.totalCents(), 2));
        }
    }

    @Template("waiting")
    private static final class Waiting extends Message {
        @Override
        String heading(Visit visit) { return "Waiting list · " + visit.slot().gallery().label(); }

        @Override
        public String render(Visit visit) {
            return summary(visit) + "\nYour group of " + visit.party().size()
                    + " is on the waiting list. Please wait for confirmation.";
        }
    }

    private final String signature;

    public VisitorNotices(String signature) {
        this.signature = Visit.requireText(signature, "signature");
    }

    public Letter prepare(Visit visit) {
        Message message = switch (visit.state()) {
            case WAITING -> new Waiting();
            case CONFIRMED -> new Ticket();
            case CANCELLED, ADMITTED -> null;
        };
        if (message == null) throw new IllegalArgumentException("Visit is no longer pending");
        var contact = visit.party().contact();
        return new Letter(contact.email(), message.subject(visit), message.signed(signature).render(visit));
    }

    public List<Letter> prepareBatch(List<Visit> visits) {
        return visits.stream().map(this::prepare).toList();
    }

    public static Renderer<Letter> preview(String... headers) {
        String prefix = String.join(" · ", headers);
        return new Renderer<>() {
            @Override
            public String render(Letter letter) {
                Objects.requireNonNull(letter);
                return prefix + " → " + letter.recipient() + "\n"
                        + letter.subject() + "\n" + letter.body();
            }
        };
    }
}
