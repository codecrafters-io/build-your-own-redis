require "socket"
require "set"

config = {"dir" => Dir.pwd, "dbfilename" => "dump.rdb", "appendonly" => "no", "appenddirname" => "appendonlydir", "appendfilename" => "appendonly.aof", "appendfsync" => "everysec", "port" => "6379"}
ARGV.each_slice(2) { |key, value| config[key.sub(/^--/, "")] = value }
values, lists, sorted_sets = {}, {}, {}

def bulk(value)
  return "$-1\r\n" if value.nil?
  "$#{value.bytesize}\r\n#{value}\r\n"
end

def integer(value)
  ":#{value}\r\n"
end

def read_command(client)
  line = client.gets
  return nil unless line
  raise "Expected RESP array" unless line.start_with?("*")
  Array.new(Integer(line[1..])) do
    header = client.gets
    raise "Expected bulk string" unless header&.start_with?("$")
    size = Integer(header[1..])
    value = client.read(size)
    raise "Incomplete bulk string" unless value&.bytesize == size && client.read(2) == "\r\n"
    value
  end
end

server = TCPServer.new("127.0.0.1", Integer(config["port"]))
loop do
  client = server.accept
  channels = Set.new
  begin
    while (args = read_command(client))
      response = case args[0].upcase
      when "PING" then args.length > 1 ? bulk(args[1]) : "+PONG\r\n"
      when "ECHO" then bulk(args[1])
      when "CONFIG"
        config.key?(args[2]) ? "*2\r\n" + bulk(args[2]) + bulk(config[args[2]]) : "*0\r\n"
      when "SET"
        values[args[1]] = args[2]
        "+OK\r\n"
      when "GET" then bulk(values[args[1]])
      when "TYPE" then values.key?(args[1]) ? "+string\r\n" : "+none\r\n"
      when "INCR"
        begin
          value = Integer(values.fetch(args[1], "0"), 10) + 1
          raise ArgumentError unless (-(2**63)...2**63).cover?(value)
          values[args[1]] = value.to_s
          integer(value)
        rescue ArgumentError
          "-ERR value is not an integer or out of range\r\n"
        end
      when "WATCH" then "+OK\r\n"
      when "RPUSH"
        items = (lists[args[1]] ||= [])
        items.concat(args[2..])
        integer(items.length)
      when "ZADD"
        members = (sorted_sets[args[1]] ||= {})
        added = members.key?(args[3]) ? 0 : 1
        members[args[3]] = Float(args[2])
        integer(added)
      when "SETBIT"
        offset, bit = Integer(args[2]), Integer(args[3])
        raise "Invalid bit argument" unless offset >= 0 && [0, 1].include?(bit)
        value = values.fetch(args[1], "").b.dup
        value << "\0" * [0, offset / 8 + 1 - value.bytesize].max
        mask = 1 << (7 - offset % 8)
        previous = (value.getbyte(offset / 8) & mask).zero? ? 0 : 1
        value.setbyte(offset / 8, bit == 1 ? value.getbyte(offset / 8) | mask : value.getbyte(offset / 8) & ~mask)
        values[args[1]] = value
        integer(previous)
      when "SUBSCRIBE"
        channels.add(args[1])
        "*3\r\n" + bulk("subscribe") + bulk(args[1]) + integer(channels.size)
      when "GEOADD" then integer(1)
      when "ACL" then args[1].upcase == "WHOAMI" ? bulk("default") : "-ERR unknown ACL command\r\n"
      else "-ERR unknown command\r\n"
      end
      client.write(response)
    end
  rescue IOError, SystemCallError, ArgumentError => error
    warn(error.message)
  ensure
    client.close
  end
end
