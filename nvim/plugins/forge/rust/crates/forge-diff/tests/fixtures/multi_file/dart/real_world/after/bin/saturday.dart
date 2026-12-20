import 'dart:convert';

import 'package:market_preorders/market_preorders.dart';

/// Replay a Saturday feed with one stock shortage and a released reservation.
Future<void> main() async {
  final grower = StallId.parse('GR-2');
  final bakery = StallId.parse('BA-12');
  final berries = Produce(
    stall: grower,
    code: 'berry',
    name: 'Fraises d’été',
    unit: Unit.punnet,
    price: const Cents(450),
  );
  final bread = Produce(
    stall: bakery,
    code: 'rye',
    name: 'Rye & fennel',
    unit: Unit.loaf,
    price: const Cents(550),
  );
  final catalogue = Catalogue([berries, bread]);
  final desk = MarketDesk.open(catalogue, {berries.key: 4, bread.key: 6});
  final ready = desk.events
      .where((event) => event.order.status == Status.ready)
      .map((event) => event.order.id)
      .toList();

  try {
    await for (final result in desk.process(requests(_feed()))) {
      final message = result.fold(
        accepted: (event) => '#${event.sequence} ${event.order.id} → ${event.order.status.name}',
        rejected: (id, reason) => '$id declined · $reason',
      );
      print(message);
    }

    final stalls = catalogue.stalls.toList()..sort((a, b) => a.comparePosition(b));
    for (final stall in stalls) {
      print(StallSheet(stall, desk.orders).render());
    }
    final pickup = PickupSummary(desk.orders);
    print(pickup.render(bullet: '→'));
    print('Prepaid value ${pickup.total.formatted}');
  } finally {
    await desk.close();
  }
  print('Ready notifications: ${(await ready).join(", ")}');
}

/// Include split JSON records and a multibyte customer name in the byte stream.
Stream<List<int>> _feed() async* {
  const log = '''
{"action":"reserve","id":"A1","customer":"Zoë","lines":[["GR-2","berry",2],["BA-12","rye",1]]}
{"action":"reserve","id":"A2","customer":"李明","lines":[["GR-2","berry",3]]}
{"action":"cancel","id":"A1","reason":"Missed train"}
{"action":"reserve","id":"A2","customer":"李明","lines":[["GR-2","berry",3]]}
{"action":"reserve","id":"A3","customer":"Renée 🥖","lines":[["BA-12","rye",2],["GR-2","berry",1]]}
{"action":"pack","id":"A2","stall":"GR-2"}
{"action":"collect","id":"A2"}
{"action":"pack","id":"A3","stall":"BA-12"}
{"action":"reserve","id":"A4","customer":"Rui","lines":[["BA-12","rye",1],["BA-12","rye",1]]}
{"action":"pack","id":"A4","stall":"BA-12"}
''';
  for (final byte in utf8.encode(log)) {
    yield [byte];
  }
}
