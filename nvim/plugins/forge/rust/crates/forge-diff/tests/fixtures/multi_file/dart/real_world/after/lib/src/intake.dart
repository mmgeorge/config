import 'dart:convert';

import 'catalogue.dart';
import 'orders.dart';

/// Decode one newline-delimited JSON command at a time across network chunks.
Stream<Request> requests(Stream<List<int>> bytes) async* {
  final lines = bytes.transform(utf8.decoder).transform(const LineSplitter());
  var number = 0;
  await for (final line in lines) {
    number++;
    if (line.trim().isEmpty) continue;
    try {
      yield decodeRequest(jsonDecode(line));
    } on FormatException catch (error) {
      throw FormatException('Line $number · ${error.message}', line);
    } on ArgumentError catch (error) {
      throw FormatException('Line $number · ${error.message}', line);
    }
  }
}

/// Match the operation before reading fields specific to one request.
Request decodeRequest(Object? input) {
  if (input case {'id': String raw, 'action': String action}) {
    final id = raw.trim();
    if (id.isEmpty) throw const FormatException('Missing order number');
    return switch ((action, input)) {
      ('reserve', {'customer': String name, 'lines': List<Object?> rows}) =>
        Reserve(id, name, rows.map(_orderLine)),
      ('pack', {'stall': String code}) => Pack(id, StallId.parse(code)),
      ('cancel', {'reason': String reason}) when reason.trim().isNotEmpty =>
        Cancel(id, reason: reason.trim()),
      ('collect', _) => Collect(id),
      _ => throw FormatException('Malformed $action request for $id'),
    };
  }
  throw const FormatException('Expected an action and order number');
}

RequestLine _orderLine(Object? row) {
  switch (row) {
    case [String stall, String code, int count]
        when count > 0 && code.trim().isNotEmpty:
      return (
        (stall: StallId.parse(stall), code: code.trim().toUpperCase()),
        count,
      );
    default:
      throw const FormatException('Expected a stall, product code and positive count');
  }
}
