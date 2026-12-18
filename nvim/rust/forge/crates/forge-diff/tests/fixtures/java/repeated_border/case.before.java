import java.util.List;

class Terminal {
    List<String> frame(String title) {
        return List.of(
            "========",
            title,
            "--------",
            "--------",
            "Ready"
        );
    }
}
