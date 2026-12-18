package museum.visits;

import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Predicate;

/** The booking desk serializes updates. Readers receive immutable snapshots. */
final class Journal<K, V> {
    record Entry<K, V>(long revision, Instant at, K key, V value) {
        <R> Entry<K, R> map(Function<? super V, ? extends R> convert) {
            return new Entry<>(revision, at, key, convert.apply(value));
        }
    }

    private final Clock clock;
    private final Function<? super V, ? extends K> keyOf;
    private final List<Entry<K, V>> changes = new ArrayList<>();

    Journal(Clock clock, Function<? super V, ? extends K> keyOf) {
        this.clock = clock;
        this.keyOf = keyOf;
    }

    void append(V value) {
        var entry = new Entry<K, V>(
                changes.size() + 1L, clock.instant(),
                keyOf.apply(value), value);
        changes.add(entry);
    }

    List<Entry<K, V>> since(long revision) {
        if (revision < 0 || revision > changes.size()) {
            throw new IllegalArgumentException("Revision outside journal");
        }
        return List.copyOf(changes.subList((int) revision, changes.size()));
    }

    void visit(K key,
               Predicate<? super V> include,
               Consumer<? super Entry<K, V>> visitor) {
        for (var entry : changes) {
            if (key.equals(entry.key()) && include.test(entry.value())) visitor.accept(entry);
        }
    }
}
