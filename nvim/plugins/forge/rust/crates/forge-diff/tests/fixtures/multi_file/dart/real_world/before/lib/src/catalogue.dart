/// A stall's short code remains stable when the grower's display name changes.
extension type const StallId._(String value) {
  static final _code = RegExp(r'^[A-Z]{2}-[1-9][0-9]*$');

  static StallId parse(String input) {
    final code = input.trim().toUpperCase();
    if (!_code.hasMatch(code)) {
      throw FormatException('Invalid stall code', input);
    }
    return StallId._(code);
  }

  String get aisle => value.substring(0, 2);
}

/// Prices use whole cents so the packing summary can sum line totals exactly.
extension type const Cents(int amount) {
  static const zero = Cents(0);

  Cents operator +(Cents other) => Cents(amount + other.amount);
  Cents operator *(int units) => Cents(amount * units);

  String get formatted {
    final whole = amount.abs() ~/ 100;
    final fraction = (amount.abs() % 100).toString().padLeft(2, '0');
    final sign = amount < 0 ? '−' : '';
    return '${sign}€$whole.$fraction';
  }
}

/// Each unit describes one increment available to a customer.
enum Unit {
  bunch('bunch', 'bunches'),
  punnet('punnet', 'punnets'),
  loaf('loaf', 'loaves');

  const Unit(this.singular, this.plural);

  final String singular;
  final String plural;

  String label(int count) => count == 1 ? singular : plural;
}

/// Product codes are unique within a stall.
typedef ProductKey = ({StallId stall, String code});

/// One row in the printed market catalogue.
final class Produce {
  final ProductKey key;
  final String name;
  final Unit unit;
  final Cents price;

  const Produce._(this.key, this.name, this.unit, this.price);

  factory Produce({
    required StallId stall,
    required String code,
    required String name,
    required Unit unit,
    required Cents price,
  }) {
    if (price.amount <= 0) throw ArgumentError.value(price, 'price');
    if (name.trim().isEmpty || code.trim().isEmpty) {
      throw ArgumentError('A listing needs a name and a code');
    }
    final key = (stall: stall, code: code.trim().toUpperCase());
    return Produce._(key, name.trim(), unit, price);
  }

  String describe(int count) => '$name · $count ${unit.label(count)}';
}

/// Resolve a market-day listing by the same composite key used in each order.
final class Catalogue {
  final Map<ProductKey, Produce> _items = {};

  Catalogue(Iterable<Produce> items) {
    for (final item in items) {
      if (_items.containsKey(item.key)) {
        throw ArgumentError('Duplicate product ${item.key}');
      }
      _items[item.key] = item;
    }
  }

  bool contains(ProductKey key) => _items.containsKey(key);

  Produce operator [](ProductKey key) {
    final item = _items[key];
    if (item == null) throw ArgumentError.value(key, 'unknown product');
    return item;
  }

  Iterable<Produce> at(StallId stall) sync* {
    for (final item in _items.values) {
      if (item.key.stall == stall) yield item;
    }
  }

  Set<StallId> get stalls => {for (final item in _items.values) item.key.stall};
}

/// Sort the aisle before the numeric stall position on printed sheets.
extension StallOrder on StallId {
  int compareSlot(StallId other) {
    final byAisle = aisle.compareTo(other.aisle);
    if (byAisle != 0) return byAisle;
    final number = int.parse(value.substring(3));
    return number.compareTo(int.parse(other.value.substring(3)));
  }
}
