import java.time.DayOfWeek;

class Roster {
    int hours(DayOfWeek day) {
        return switch (day) {
            case SATURDAY, SUNDAY -> 4;
            default -> 8;
        };
    }
}
