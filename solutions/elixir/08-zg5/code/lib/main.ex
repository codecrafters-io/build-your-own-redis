defmodule Server do
  use Application
  import Bitwise

  def start(_type, _args), do: Supervisor.start_link([], strategy: :one_for_one)

  def listen(args) do
    config = %{"dir" => File.cwd!(), "dbfilename" => "dump.rdb", "appendonly" => "no", "appenddirname" => "appendonlydir", "appendfilename" => "appendonly.aof", "appendfsync" => "everysec", "port" => "6379"}
    config = Enum.reduce(Enum.chunk_every(args, 2), config, fn
      [key, value], result -> Map.put(result, String.trim_leading(key, "--"), value)
      _, result -> result
    end)
    {:ok, socket} = :gen_tcp.listen(String.to_integer(config["port"]), [:binary, active: false, reuseaddr: true])
    accept(socket, %{config: config, values: %{}, lists: %{}, sets: %{}})
  end

  defp accept(socket, state) do
    {:ok, client} = :gen_tcp.accept(socket)
    state = serve(client, state, MapSet.new())
    :gen_tcp.close(client)
    accept(socket, state)
  end

  defp line(client, buffer \\ "") do
    case :gen_tcp.recv(client, 1) do
      {:ok, "\n"} -> {:ok, String.trim_trailing(buffer, "\r")}
      {:ok, byte} -> line(client, buffer <> byte)
      error -> error
    end
  end

  defp arguments(_client, 0, args), do: {:ok, Enum.reverse(args)}
  defp arguments(client, count, args) do
    with {:ok, "$" <> size} <- line(client),
         length when length >= 0 <- String.to_integer(size),
         {:ok, value} <- if(length == 0, do: {:ok, ""}, else: :gen_tcp.recv(client, length)),
         {:ok, "\r\n"} <- :gen_tcp.recv(client, 2) do
      arguments(client, count - 1, [value | args])
    else
      _ -> {:error, :invalid_resp}
    end
  end

  defp serve(client, state, channels) do
    with {:ok, "*" <> count} <- line(client),
         {:ok, [command | args]} <- arguments(client, String.to_integer(count), []) do
      {response, state, channels} = execute([String.upcase(command) | args], state, channels)
      case :gen_tcp.send(client, encode(response)) do
        :ok -> serve(client, state, channels)
        _ -> state
      end
    else
      _ -> state
    end
  end

  defp encode({:simple, value}), do: "+" <> value <> "\r\n"
  defp encode({:error, value}), do: "-ERR " <> value <> "\r\n"
  defp encode(nil), do: "$-1\r\n"
  defp encode(value) when is_integer(value), do: ":#{value}\r\n"
  defp encode(value) when is_binary(value), do: "$#{byte_size(value)}\r\n#{value}\r\n"
  defp encode(value) when is_list(value), do: "*#{length(value)}\r\n" <> Enum.map_join(value, &encode/1)

  defp execute(args, state, channels) do
    {response, state} = case args do
      ["PING"] -> {{:simple, "PONG"}, state}
      ["PING", message] -> {message, state}
      ["ECHO", message] -> {message, state}
      ["CONFIG", operation, key] ->
        response = if String.upcase(operation) == "GET" and Map.has_key?(state.config, key), do: [key, state.config[key]], else: []
        {response, state}
      ["SET", key, value | _] -> {{:simple, "OK"}, %{state | values: Map.put(state.values, key, value)}}
      ["GET", key] -> {state.values[key], state}
      ["TYPE", key] -> {{:simple, if(Map.has_key?(state.values, key), do: "string", else: "none")}, state}
      ["INCR", key] ->
        case Integer.parse(Map.get(state.values, key, "0")) do
          {value, ""} when value >= -9223372036854775808 and value < 9223372036854775807 ->
            {value + 1, %{state | values: Map.put(state.values, key, Integer.to_string(value + 1))}}
          _ -> {{:error, "value is not an integer or out of range"}, state}
        end
      ["WATCH" | _] -> {{:simple, "OK"}, state}
      ["RPUSH", key | values] ->
        items = Map.get(state.lists, key, []) ++ values
        {length(items), %{state | lists: Map.put(state.lists, key, items)}}
      ["ZADD", key, score, member] ->
        members = Map.get(state.sets, key, %{})
        added = if Map.has_key?(members, member), do: 0, else: 1
        {added, %{state | sets: Map.put(state.sets, key, Map.put(members, member, String.to_float(if String.contains?(score, "."), do: score, else: score <> ".0")))}}
      ["SETBIT", key, position, bit] ->
        offset = String.to_integer(position)
        if offset < 0 or bit not in ["0", "1"] do
          {{:error, "invalid bit argument"}, state}
        else
          data = Map.get(state.values, key, "")
          index = div(offset, 8)
          data = data <> :binary.copy(<<0>>, max(0, index + 1 - byte_size(data)))
          <<prefix::binary-size(index), byte, suffix::binary>> = data
          mask = 1 <<< (7 - rem(offset, 8))
          previous = if (byte &&& mask) == 0, do: 0, else: 1
          byte = if bit == "1", do: byte ||| mask, else: byte &&& bnot(mask)
          {previous, %{state | values: Map.put(state.values, key, prefix <> <<byte>> <> suffix)}}
        end
      ["SUBSCRIBE", channel] -> {["subscribe", channel, MapSet.size(MapSet.put(channels, channel))], state}
      ["GEOADD", _key, _longitude, _latitude, _member] -> {1, state}
      ["ACL", operation] -> {if(String.upcase(operation) == "WHOAMI", do: "default", else: {:error, "unknown ACL command"}), state}
      _ -> {{:error, "unknown command"}, state}
    end
    channels = case args do ["SUBSCRIBE", channel] -> MapSet.put(channels, channel); _ -> channels end
    {response, state, channels}
  end
end

defmodule CLI do
  def main(args) do
    {:ok, _} = Application.ensure_all_started(:codecrafters_redis)
    Server.listen(args)
  end
end
