import 'dart:async';

import 'catalogue.dart';
import 'orders.dart';
import 'stock.dart';

/// Each successful command produces one event with an immutable order snapshot.
typedef MarketEvent = ({int sequence, Request request, Order order});

sealed class DispatchResult {
  const DispatchResult();

  /// Keep branch-specific details inside the result when formatting a response.
  T fold<T>({
    required T Function(MarketEvent event) accepted,
    required T Function(String id, String reason) rejected,
  }) => switch (this) {
    _Accepted(:final event) => accepted(event),
    _Rejected(:final id, :final reason) => rejected(id, reason),
  };
}

final class _Accepted extends DispatchResult {
  final MarketEvent event;
  const _Accepted(this.event);
}

final class _Rejected extends DispatchResult {
  final String id;
  final String reason;
  const _Rejected(this.id, this.reason);
}

mixin _Publication {
  final _events = StreamController<MarketEvent>.broadcast();
  int _sequence = 0;

  Stream<MarketEvent> get events => _events.stream;
  bool get closed => _events.isClosed;

  MarketEvent _publish(Request request, Order order) {
    final event = (sequence: ++_sequence, request: request, order: order);
    _events.add(event);
    return event;
  }

  Future<void> close() => _events.close();
}

/// Serialize stock and order changes before notifying stall subscribers.
final class MarketDesk with _Publication {
  final Catalogue catalogue;
  final Stockroom _stock;
  final Map<String, Order> _orders = {};

  MarketDesk(this.catalogue, this._stock);

  factory MarketDesk.open(Catalogue catalogue, Map<ProductKey, int> opening) {
    for (final key in opening.keys) {
      if (!catalogue.contains(key)) {
        throw ArgumentError.value(key, 'opening', 'Unknown product');
      }
    }
    return MarketDesk(catalogue, Stockroom(opening));
  }

  List<Order> get orders => List.unmodifiable(_orders.values);

  Order operator [](String id) {
    final order = _orders[id];
    if (order == null) throw StateError('Unknown order $id');
    return order;
  }

  /// Process each command fully before requesting another from the upstream feed.
  Stream<DispatchResult> process(Stream<Request> input) async* {
    await for (final request in input) {
      yield dispatch(request);
    }
  }

  DispatchResult dispatch(Request request) {
    if (closed) throw StateError('Market desk closed');
    try {
      final next = switch (request) {
        Reserve() => _open(request),
        Pack(:final id, :final stall) => this[id].pack(stall),
        Cancel(:final id) => this[id].cancel(),
        Collect(:final id) => this[id].collect(),
      };
      if (request is Cancel || request is Collect) _stock.close(next);
      _orders[request.id] = next;
      return _Accepted(_publish(request, next));
    } on Shortage catch (error) {
      return _Rejected(request.id, error.toString());
    } on StateError catch (error) {
      return _Rejected(request.id, error.message);
    } on ArgumentError catch (error) {
      return _Rejected(request.id, error.toString());
    }
  }

  Order _open(Reserve request) {
    if (_orders.containsKey(request.id)) {
      throw StateError('Duplicate order ${request.id}');
    }
    final order = Order.fromRequest(request, catalogue);
    _stock.reserve(order);
    return order;
  }
}
