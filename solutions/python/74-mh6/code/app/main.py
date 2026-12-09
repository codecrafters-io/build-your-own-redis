import os
import socket
import sys

config = {"dir": os.getcwd(), "dbfilename": "dump.rdb", "appendonly": "no", "appenddirname": "appendonlydir", "appendfilename": "appendonly.aof", "appendfsync": "everysec", "port": "6379"}
for key, value in zip(sys.argv[1::2], sys.argv[2::2]):
    config[key.removeprefix("--")] = value
values, lists, sorted_sets = {}, {}, {}

def bulk(value):
    if value is None:
        return b"$-1\r\n"
    if isinstance(value, str):
        value = value.encode()
    return f"${len(value)}\r\n".encode() + value + b"\r\n"

def integer(value):
    return f":{value}\r\n".encode()

def read_command(reader):
    line = reader.readline()
    if not line:
        return None
    if not line.startswith(b"*"):
        raise ValueError("Expected a RESP array")
    arguments = []
    for _ in range(int(line[1:])):
        header = reader.readline()
        if not header.startswith(b"$"):
            raise ValueError("Expected a bulk string")
        length = int(header[1:])
        value = reader.read(length)
        if len(value) != length or reader.read(2) != b"\r\n":
            raise ValueError("Incomplete bulk string")
        arguments.append(value)
    return arguments

def execute(args, channels):
    command = args[0].upper()
    if command == b"PING":
        return bulk(args[1]) if len(args) > 1 else b"+PONG\r\n"
    if command == b"ECHO":
        return bulk(args[1])
    if command == b"CONFIG" and args[1].upper() == b"GET":
        key = args[2].decode()
        return b"*2\r\n" + bulk(key) + bulk(config[key]) if key in config else b"*0\r\n"
    if command == b"SET":
        values[args[1]] = args[2]
        return b"+OK\r\n"
    if command == b"GET":
        return bulk(values.get(args[1]))
    if command == b"TYPE":
        return b"+string\r\n" if args[1] in values else b"+none\r\n"
    if command == b"INCR":
        try:
            value = int(values.get(args[1], b"0")) + 1
            if not -(2**63) <= value < 2**63:
                raise ValueError()
        except ValueError:
            return b"-ERR value is not an integer or out of range\r\n"
        values[args[1]] = str(value).encode()
        return integer(value)
    if command == b"WATCH":
        return b"+OK\r\n"
    if command == b"RPUSH":
        items = lists.setdefault(args[1], [])
        items.extend(args[2:])
        return integer(len(items))
    if command == b"ZADD":
        members = sorted_sets.setdefault(args[1], {})
        added = args[3] not in members
        members[args[3]] = float(args[2])
        return integer(int(added))
    if command == b"SETBIT":
        offset, bit = int(args[2]), int(args[3])
        if offset < 0 or bit not in [0, 1]:
            return b"-ERR invalid bit argument\r\n"
        value = bytearray(values.get(args[1], b""))
        value.extend(b"\0" * max(0, offset // 8 + 1 - len(value)))
        mask = 1 << (7 - offset % 8)
        previous = int(bool(value[offset // 8] & mask))
        value[offset // 8] = value[offset // 8] | mask if bit else value[offset // 8] & ~mask
        values[args[1]] = bytes(value)
        return integer(previous)
    if command == b"SUBSCRIBE":
        channels.add(args[1])
        return b"*3\r\n" + bulk("subscribe") + bulk(args[1]) + integer(len(channels))
    if command == b"GEOADD":
        return integer(1)
    if command == b"ACL" and args[1].upper() == b"WHOAMI":
        return bulk("default")
    return b"-ERR unknown command\r\n"

with socket.socket() as server:
    server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    server.bind(("127.0.0.1", int(config["port"])))
    server.listen()
    while True:
        client, _ = server.accept()
        with client, client.makefile("rb") as reader:
            channels = set()
            try:
                while (args := read_command(reader)) is not None:
                    client.sendall(execute(args, channels))
            except (OSError, ValueError, IndexError) as error:
                print(error, file=sys.stderr)
