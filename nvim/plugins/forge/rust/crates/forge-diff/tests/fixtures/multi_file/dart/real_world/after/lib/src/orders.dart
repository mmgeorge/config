import 'catalogue.dart';

/// Pair a printed product code with its requested number of sale units.
typedef RequestLine = (ProductKey, int);

/// Lock in the unit price and display name when an order is accepted.
typedef OrderLine = ({Produce product, int count});

/// Only commands in this library may transition a preorder.
sealed class Request {
  final String id;

  const Request(this.id);
}

final class Reserve extends Request {
  final String customer;
  final List<RequestLine> lines;

  Reserve._(super.id, this.customer, this.lines);

  factory Reserve(String id, String customer, Iterable<RequestLine> entries) {
    final quantities = <ProductKey, int>{};
    if (id.trim().isEmpty || customer.trim().isEmpty) {
      throw ArgumentError('A reservation needs an order number and a customer');
    }
    for (final (key, count) in entries) {
      if (count <= 0) throw ArgumentError.value(count, 'count');
      quantities.update(key, (n) => n + count, ifAbsent: () => count);
    }
    if (quantities.isEmpty) throw ArgumentError('Empty basket');
    return Reserve._(
      id.trim(),
      customer.trim(),
      List.unmodifiable([
        for (final MapEntry(:key, :value) in quantities.entries) (key, value),
      ]),
    );
  }
}

final class Pack extends Request {
  final StallId stall;

  const Pack(super.id, this.stall);
}

final class Cancel extends Request {
  final String reason;

  const Cancel(super.id, {required this.reason});
}

final class Collect extends Request {
  const Collect(super.id);
}

/// The desk retains completed and cancelled orders for reconciliation.
enum Status { reserved, packing, ready, collected, cancelled }

/// An immutable snapshot lets the event stream retain each transition.
final class Order {
  final String id;
  final String customer;
  final List<OrderLine> lines;
  final Set<StallId> packed;
  final Status status;

  const Order._(this.id, this.customer, this.lines, this.packed, this.status);

  factory Order.fromRequest(Reserve request, Catalogue catalogue) {
    final lines = [
      for (final (key, count) in request.lines)
        (product: catalogue[key], count: count),
    ];
    return Order._(
      request.id,
      request.customer,
      List.unmodifiable(lines),
      const <StallId>{},
      Status.reserved,
    );
  }

  Set<StallId> get stalls => {for (final line in lines) line.product.key.stall};

  Cents get total => lines.fold<Cents>(
    Cents.zero,
    (sum, line) => sum + line.product.price * line.count,
  );

  /// Mark one participating stall as packed and recompute pickup readiness.
  Order pack(StallId stall) {
    if (status != Status.reserved && status != Status.packing) {
      throw StateError('Order $id cannot be packed in $status');
    }
    if (!stalls.contains(stall) || packed.contains(stall)) {
      throw StateError('No outstanding bag for ${stall.value}');
    }
    final next = {...packed, stall};
    final state = next.containsAll(stalls) ? Status.ready : Status.packing;
    return Order._(id, customer, lines, Set.unmodifiable(next), state);
  }

  Order collect() {
    if (status != Status.ready) throw StateError('Order $id is not ready');
    return Order._(id, customer, lines, packed, Status.collected);
  }

  Order cancel() {
    if (status == Status.collected || status == Status.cancelled) {
      throw StateError('Order $id is already closed');
    }
    return Order._(id, customer, lines, packed, Status.cancelled);
  }
}
