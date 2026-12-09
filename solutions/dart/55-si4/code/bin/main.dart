import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

class Simple {
  final String text;
  Simple(this.text);
}

class Failure {
  final String text;
  Failure(this.text);
}

List<int> encode(Object? value) {
  if (value == null) return utf8.encode('\$-1\r\n');
  if (value is Simple) return utf8.encode('+${value.text}\r\n');
  if (value is Failure) return utf8.encode('-ERR ${value.text}\r\n');
  if (value is int) return utf8.encode(':$value\r\n');
  if (value is Uint8List) return [...utf8.encode('\$${value.length}\r\n'), ...value, 13, 10];
  if (value is List) return [...utf8.encode('*${value.length}\r\n'), ...value.expand(encode)];
  final data = utf8.encode(value as String);
  return [...utf8.encode('\$${data.length}\r\n'), ...data, 13, 10];
}

int lineEnd(List<int> data, int start) {
  for (var i = start; i + 1 < data.length; i++) {
    if (data[i] == 13 && data[i + 1] == 10) return i;
  }
  return -1;
}

(List<Uint8List>, int)? readCommand(List<int> data) {
  final first = lineEnd(data, 0);
  if (first < 0) return null;
  if (data[0] != 42) throw FormatException('Expected RESP array');
  final count = int.parse(String.fromCharCodes(data.sublist(1, first)));
  if (count < 1) throw FormatException('Empty command');
  final args = <Uint8List>[];
  var position = first + 2;
  for (var i = 0; i < count; i++) {
    final end = lineEnd(data, position);
    if (end < 0) return null;
    if (data[position] != 36) throw FormatException('Expected bulk string');
    final length = int.parse(String.fromCharCodes(data.sublist(position + 1, end)));
    if (length < 0) throw FormatException('Negative bulk length');
    if (data.length < end + 2 + length + 2) return null;
    if (data[end + 2 + length] != 13 || data[end + 3 + length] != 10) throw FormatException('Invalid bulk terminator');
    args.add(Uint8List.fromList(data.sublist(end + 2, end + 2 + length)));
    position = end + 4 + length;
  }
  return (args, position);
}

class Redis {
  final Map<String, String> config;
  final values = <String, Uint8List>{};
  final lists = <String, List<Uint8List>>{};
  final sortedSets = <String, Map<String, double>>{};
  Redis(this.config);

  Object? execute(List<Uint8List> args, Set<String> channels) {
    final command = utf8.decode(args[0]).toUpperCase();
    final key = args.length > 1 ? utf8.decode(args[1]) : '';
    switch (command) {
      case 'PING': return args.length > 1 ? args[1] : Simple('PONG');
      case 'ECHO': return args[1];
      case 'CONFIG':
        final option = utf8.decode(args[2]);
        return config.containsKey(option) ? [option, config[option]] : [];
      case 'SET': values[key] = args[2]; return Simple('OK');
      case 'GET': return values[key];
      case 'TYPE': return Simple(values.containsKey(key) ? 'string' : 'none');
      case 'INCR':
        final previous = BigInt.tryParse(utf8.decode(values[key] ?? utf8.encode('0')));
        if (previous == null) return Failure('value is not an integer or out of range');
        final next = previous + BigInt.one;
        if (next < -(BigInt.one << 63) || next >= BigInt.one << 63) return Failure('increment would overflow');
        values[key] = Uint8List.fromList(utf8.encode(next.toString())); return next.toInt();
      case 'WATCH': return Simple('OK');
      case 'RPUSH':
        final items = lists.putIfAbsent(key, () => []);
        items.addAll(args.skip(2)); return items.length;
      case 'ZADD':
        final members = sortedSets.putIfAbsent(key, () => {});
        final member = utf8.decode(args[3]);
        final added = members.containsKey(member) ? 0 : 1;
        members[member] = double.parse(utf8.decode(args[2])); return added;
      case 'SETBIT':
        final offset = int.parse(utf8.decode(args[2]));
        final bit = int.parse(utf8.decode(args[3]));
        if (offset < 0 || (bit != 0 && bit != 1)) return Failure('invalid bit argument');
        final old = values[key] ?? Uint8List(0);
        final index = offset ~/ 8;
        final data = Uint8List(old.length > index ? old.length : index + 1);
        data.setRange(0, old.length, old);
        final mask = 1 << (7 - offset % 8);
        final previous = data[index] & mask == 0 ? 0 : 1;
        data[index] = bit == 1 ? data[index] | mask : data[index] & ~mask;
        values[key] = data; return previous;
      case 'SUBSCRIBE': channels.add(key); return ['subscribe', args[1], channels.length];
      case 'GEOADD': return 1;
      case 'ACL': return key.toUpperCase() == 'WHOAMI' ? 'default' : Failure('unknown ACL command');
      default: return Failure('unknown command');
    }
  }
}

Future<void> main(List<String> args) async {
  final config = {'dir': Directory.current.path, 'dbfilename': 'dump.rdb', 'appendonly': 'no', 'appenddirname': 'appendonlydir', 'appendfilename': 'appendonly.aof', 'appendfsync': 'everysec', 'port': '6379'};
  for (var i = 0; i + 1 < args.length; i += 2) config[args[i].replaceFirst(RegExp(r'^--'), '')] = args[i + 1];
  final redis = Redis(config);
  final server = await ServerSocket.bind(InternetAddress.loopbackIPv4, int.parse(config['port']!));
  await for (final client in server) {
    var buffered = <int>[];
    final channels = <String>{};
    client.listen((chunk) {
      buffered.addAll(chunk);
      try {
        while (buffered.isNotEmpty) {
          final parsed = readCommand(buffered);
          if (parsed == null) return;
          buffered = buffered.sublist(parsed.$2);
          client.add(encode(redis.execute(parsed.$1, channels)));
        }
      } on FormatException catch (error) { stderr.writeln(error); client.destroy(); }
    }, onError: (Object error) => stderr.writeln(error), onDone: client.destroy);
  }
}
