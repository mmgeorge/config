import 'catalogue.dart';
import 'orders.dart';

/// A reusable template for the dispatcher's printed stall slips.
abstract class PackingList {
  const PackingList();

  String get title;
  Iterable<String> rows();

  String render({String bullet = '•'}) {
    final body = rows().map((row) => '$bullet $row').join('\n');
    return body.isEmpty ? '$title · clear' : '$title\n$body';
  }
}

/// List only unresolved bags, even when another stall has packed the same order.
final class StallSheet extends PackingList {
  final StallId stall;
  final List<Order> orders;

  StallSheet(this.stall, Iterable<Order> orders) : orders = List.unmodifiable(orders);

  @override
  String get title => 'Pack at ${stall.value}';

  @override
  Iterable<String> rows() sync* {
    for (final order in orders) {
      if (!order.outstandingAt(stall)) continue;
      yield* _items(order);
    }
  }

  Iterable<String> _items(Order order) sync* {
    for (final (:product, :count) in order.lines) {
      if (product.key.stall == stall) {
        yield '${order.id} · ${order.customer} · ${product.describe(count)}';
      }
    }
  }
}

/// Show prepaid orders waiting at the customer collection point.
final class PickupSummary extends PackingList {
  final List<Order> _ready;

  PickupSummary(Iterable<Order> orders)
      : _ready = (orders.where((order) => order.status == Status.ready).toList()
          ..sort((left, right) => left.customer.compareTo(right.customer)));

  @override
  String get title => 'Collection desk · ${_ready.length} ready';

  Cents get total => _ready.fold(Cents.zero, (amount, order) => amount + order.total);

  @override
  Iterable<String> rows() sync* {
    for (final Order(:id, :customer, :total) in _ready) {
      yield '$customer · $id · ${total.formatted}';
    }
  }
}

extension on Order {
  bool outstandingAt(StallId stall) => switch (status) {
    Status.reserved || Status.packing => stalls.contains(stall) && !packed.contains(stall),
    _ => false,
  };
}
