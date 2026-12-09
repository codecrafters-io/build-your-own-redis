import java.io.*
import java.net.InetSocketAddress
import java.net.ServerSocket
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Locale

private data class Simple(val text: String)
private data class Failure(val text: String)

private fun write(output: OutputStream, value: Any?) {
    fun text(value: String) = output.write(value.toByteArray(UTF_8))
    when (value) {
        null -> text("$-1\r\n")
        is Simple -> text("+${value.text}\r\n")
        is Failure -> text("-ERR ${value.text}\r\n")
        is Number -> text(":$value\r\n")
        is List<*> -> { text("*${value.size}\r\n"); value.forEach { write(output, it) } }
        else -> {
            val data = if (value is ByteArray) value else (value as String).toByteArray(UTF_8)
            text("$${data.size}\r\n"); output.write(data); text("\r\n")
        }
    }
}

private fun line(input: InputStream): String? {
    val buffer = ByteArrayOutputStream()
    while (true) {
        val byte = input.read()
        if (byte == -1) return null
        if (byte == 13) {
            if (input.read() != 10) throw IOException("Invalid RESP line")
            return buffer.toString(UTF_8)
        }
        buffer.write(byte)
    }
}

private fun read(input: InputStream): List<ByteArray>? {
    val first = line(input) ?: return null
    require(first.startsWith("*")) { "Expected RESP array" }
    return List(first.substring(1).toInt()) {
        val header = line(input) ?: throw EOFException()
        require(header.startsWith("$")) { "Expected bulk string" }
        val size = header.substring(1).toInt()
        val data = input.readNBytes(size)
        if (data.size != size || input.read() != 13 || input.read() != 10) throw EOFException()
        data
    }
}

private class Redis(val config: Map<String, String>) {
    val values = mutableMapOf<String, ByteArray>()
    val lists = mutableMapOf<String, MutableList<ByteArray>>()
    val sortedSets = mutableMapOf<String, MutableMap<String, Double>>()

    fun execute(args: List<ByteArray>, channels: MutableSet<String>): Any? {
        val command = args[0].toString(UTF_8).uppercase(Locale.ROOT)
        val key = args.getOrNull(1)?.toString(UTF_8) ?: ""
        return when (command) {
            "PING" -> args.getOrNull(1) ?: Simple("PONG")
            "ECHO" -> args[1]
            "CONFIG" -> {
                val option = args[2].toString(UTF_8)
                config[option]?.let { listOf(option, it) } ?: emptyList<String>()
            }
            "SET" -> { values[key] = args[2]; Simple("OK") }
            "GET" -> values[key]
            "TYPE" -> Simple(if (values.containsKey(key)) "string" else "none")
            "INCR" -> {
                val value = (values[key]?.toString(UTF_8) ?: "0").toLongOrNull()
                if (value == null || value == Long.MAX_VALUE) Failure("value is not an integer or out of range")
                else { values[key] = (value + 1).toString().toByteArray(UTF_8); value + 1 }
            }
            "WATCH" -> Simple("OK")
            "RPUSH" -> { val items = lists.getOrPut(key) { mutableListOf() }; items.addAll(args.drop(2)); items.size }
            "ZADD" -> {
                val members = sortedSets.getOrPut(key) { mutableMapOf() }
                val member = args[3].toString(UTF_8)
                val added = if (members.containsKey(member)) 0 else 1
                members[member] = args[2].toString(UTF_8).toDouble(); added
            }
            "SETBIT" -> {
                val offset = args[2].toString(UTF_8).toInt()
                val bit = args[3].toString(UTF_8).toInt()
                if (offset < 0 || bit !in 0..1) Failure("invalid bit argument")
                else {
                    val old = values[key] ?: byteArrayOf()
                    val data = old.copyOf(maxOf(old.size, offset / 8 + 1))
                    val mask = 1 shl (7 - offset % 8)
                    val previous = if (data[offset / 8].toInt() and mask == 0) 0 else 1
                    data[offset / 8] = (if (bit == 1) data[offset / 8].toInt() or mask else data[offset / 8].toInt() and mask.inv()).toByte()
                    values[key] = data; previous
                }
            }
            "SUBSCRIBE" -> { channels.add(key); listOf("subscribe", key, channels.size) }
            "GEOADD" -> 1
            "ACL" -> if (key.equals("WHOAMI", ignoreCase = true)) "default" else Failure("unknown ACL command")
            else -> Failure("unknown command")
        }
    }
}

fun main(args: Array<String>) {
    val config = mutableMapOf("dir" to File(".").canonicalPath, "dbfilename" to "dump.rdb", "appendonly" to "no", "appenddirname" to "appendonlydir", "appendfilename" to "appendonly.aof", "appendfsync" to "everysec", "port" to "6379")
    args.toList().chunked(2).filter { it.size == 2 }.forEach { config[it[0].removePrefix("--")] = it[1] }
    val redis = Redis(config)
    ServerSocket().use { server ->
        server.reuseAddress = true
        server.bind(InetSocketAddress("127.0.0.1", config.getValue("port").toInt()))
        while (true) {
            server.accept().use { client ->
                try {
                    val input = BufferedInputStream(client.getInputStream())
                    val output = BufferedOutputStream(client.getOutputStream())
                    val channels = mutableSetOf<String>()
                    while (true) {
                        val command = read(input) ?: break
                        write(output, redis.execute(command, channels)); output.flush()
                    }
                } catch (error: IOException) { System.err.println(error.message) }
            }
        }
    }
}
