import java.util.List;

class ReadingLog {
    List<Integer> latest(List<Integer> readings) {
        return readings.stream()
            .filter(value -> value >= 0)
            .sorted()
            .limit(10)
            .toList();
    }
}
