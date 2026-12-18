import 'catalogue.dart';
import 'orders.dart';

/// Report the specific product that prevented a basket from being reserved.
final class Shortage implements Exception {
  final ProductKey key;
  final int requested;
  final int available;

  const Shortage(this.key, {required this.requested, required this.available});

  @override
  String toString() =>
      '${key.stall.value}/${key.code} · $requested requested, $available available';
}

/// Read stock through a shared interface for both reservation and packing tools.
abstract interface class Inventory<Key> {
  int available(Key key);
}

abstract base class StockIndex<Key> implements Inventory<Key> {
  final Map<Key, int> _balance;

  StockIndex(Map<Key, int> opening) : _balance = Map.of(opening) {
    if (_balance.values.any((count) => count < 0)) {
      throw ArgumentError('Opening quantities cannot be negative');
    }
  }

  @override
  int available(Key key) => _balance[key] ?? 0;
}

/// Validate the complete basket before subtracting a single unit.
base mixin Reservations on StockIndex<ProductKey> {
  void _reserve(Order order) {
    for (final (:product, :count) in order.lines) {
      final quantity = available(product.key);
      if (quantity < count) {
        throw Shortage(product.key, requested: count, available: quantity);
      }
    }
    for (final (:product, :count) in order.lines) {
      _balance[product.key] = available(product.key) - count;
    }
  }

  void _release(Order order) {
    for (final (:product, :count) in order.lines) {
      _balance[product.key] = available(product.key) + count;
    }
  }
}

/// Track an order until its bags have been collected or returned to stock.
final class Stockroom extends StockIndex<ProductKey> with Reservations {
  final Map<String, Order> _held = {};

  Stockroom(super.opening);

  void reserve(Order order) {
    if (_held.containsKey(order.id) || order.status != Status.reserved) {
      throw StateError('Invalid reservation for ${order.id}');
    }
    _reserve(order);
    _held[order.id] = order;
  }

  void close(Order order) {
    if (order.status != Status.cancelled && order.status != Status.collected) {
      throw StateError('Order ${order.id} is still open');
    }
    final held = _held.remove(order.id);
    if (held == null) throw StateError('Missing hold for ${order.id}');
    if (order.status == Status.cancelled) _release(held);
  }
}
