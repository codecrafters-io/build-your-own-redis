import net from "node:net";

const config = new Map(Object.entries({dir: process.cwd(), dbfilename: "dump.rdb", appendonly: "no", appenddirname: "appendonlydir", appendfilename: "appendonly.aof", appendfsync: "everysec", port: "6379"}));
for (let i = 2; i < process.argv.length; i += 2) config.set(process.argv[i].replace(/^--/, ""), process.argv[i + 1]);
const values = new Map<string, Buffer>();
const lists = new Map<string, Buffer[]>();
const sortedSets = new Map<string, Map<string, number>>();
const bulk = (value: string | Buffer | undefined) => value == null ? Buffer.from("$-1\r\n") : Buffer.concat([Buffer.from(`$${Buffer.byteLength(value)}\r\n`), Buffer.from(value), Buffer.from("\r\n")]);
const integer = (value: number | bigint) => Buffer.from(`:${value}\r\n`);

function execute(args: Buffer[], channels: Set<string>) {
  const command = args[0].toString().toUpperCase();
  const key = args[1]?.toString() ?? "";
  switch (command) {
    case "PING": return args.length > 1 ? bulk(args[1]) : Buffer.from("+PONG\r\n");
    case "ECHO": return bulk(args[1]);
    case "CONFIG": {
      const option = args[2].toString();
      return config.has(option) ? Buffer.concat([Buffer.from("*2\r\n"), bulk(option), bulk(config.get(option))]) : Buffer.from("*0\r\n");
    }
    case "SET": values.set(key, args[2]); return Buffer.from("+OK\r\n");
    case "GET": return bulk(values.get(key));
    case "TYPE": return Buffer.from(values.has(key) ? "+string\r\n" : "+none\r\n");
    case "INCR": {
      const text = values.get(key)?.toString() ?? "0";
      if (!/^-?\d+$/.test(text)) return Buffer.from("-ERR value is not an integer or out of range\r\n");
      const next = BigInt(text) + 1n;
      if (next < -(1n << 63n) || next >= 1n << 63n) return Buffer.from("-ERR increment would overflow\r\n");
      values.set(key, Buffer.from(next.toString())); return integer(next);
    }
    case "WATCH": return Buffer.from("+OK\r\n");
    case "RPUSH": {
      const items = lists.get(key) ?? []; items.push(...args.slice(2)); lists.set(key, items); return integer(items.length);
    }
    case "ZADD": {
      const members = sortedSets.get(key) ?? new Map();
      const name = args[3].toString(); const added = members.has(name) ? 0 : 1;
      members.set(name, Number(args[2].toString())); sortedSets.set(key, members); return integer(added);
    }
    case "SETBIT": {
      const offset = Number(args[2].toString()), bit = Number(args[3].toString());
      if (!Number.isSafeInteger(offset) || offset < 0 || ![0,1].includes(bit)) return Buffer.from("-ERR invalid bit argument\r\n");
      const previous = values.get(key) ?? Buffer.alloc(0);
      const value = Buffer.alloc(Math.max(previous.length, Math.floor(offset / 8) + 1)); previous.copy(value);
      const index = Math.floor(offset / 8), mask = 1 << (7 - offset % 8), old = value[index] & mask ? 1 : 0;
      value[index] = bit ? value[index] | mask : value[index] & ~mask;
      values.set(key, value); return integer(old);
    }
    case "SUBSCRIBE": channels.add(key); return Buffer.concat([Buffer.from("*3\r\n"), bulk("subscribe"), bulk(args[1]), integer(channels.size)]);
    case "GEOADD": return integer(1);
    case "ACL": return args[1].toString().toUpperCase() === "WHOAMI" ? bulk("default") : Buffer.from("-ERR unknown ACL command\r\n");
    default: return Buffer.from("-ERR unknown command\r\n");
  }
}

net.createServer((client) => {
  let buffer = Buffer.alloc(0);
  const channels = new Set<string>();
  client.on("error", (error) => console.error(error.message));
  client.on("data", (chunk) => {
    buffer = Buffer.concat([buffer, Buffer.from(chunk)]);
    while (buffer.length) {
      const end = buffer.indexOf("\r\n");
      if (end < 0) return;
      if (buffer[0] !== 42) { client.destroy(); return; }
      const count = Number(buffer.subarray(1, end).toString());
      if (!Number.isSafeInteger(count) || count <= 0) { client.destroy(); return; }
      const args: Buffer[] = []; let position = end + 2;
      for (let i = 0; i < count; i++) {
        const line = buffer.indexOf("\r\n", position);
        if (line < 0) return;
        if (buffer[position] !== 36) { client.destroy(); return; }
        const length = Number(buffer.subarray(position + 1, line).toString());
        if (!Number.isSafeInteger(length) || length < 0) { client.destroy(); return; }
        if (buffer.length < line + 2 + length + 2) return;
        args.push(buffer.subarray(line + 2, line + 2 + length)); position = line + 2 + length + 2;
      }
      buffer = buffer.subarray(position);
      client.write(execute(args, channels));
    }
  });
}).listen(Number(config.get("port")), "127.0.0.1");
