package codecrafters_redis

import java.io.*
import java.net.{InetSocketAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Locale
import scala.collection.mutable

object Server {
  case class Simple(text: String)
  case class Failure(text: String)
  val values = mutable.Map.empty[String, Array[Byte]]
  val lists = mutable.Map.empty[String, mutable.ArrayBuffer[Array[Byte]]]
  val sortedSets = mutable.Map.empty[String, mutable.Map[String, Double]]
  val config = mutable.Map("dir" -> new File(".").getCanonicalPath, "dbfilename" -> "dump.rdb", "appendonly" -> "no", "appenddirname" -> "appendonlydir", "appendfilename" -> "appendonly.aof", "appendfsync" -> "everysec", "port" -> "6379")

  def write(output: OutputStream, value: Any): Unit = {
    def text(value: String): Unit = output.write(value.getBytes(UTF_8))
    value match {
      case null => text("$-1\r\n")
      case Simple(value) => text("+" + value + "\r\n")
      case Failure(value) => text("-ERR " + value + "\r\n")
      case number: Int => text(":" + number + "\r\n")
      case number: Long => text(":" + number + "\r\n")
      case items: Seq[?] => text("*" + items.size + "\r\n"); items.foreach(write(output, _))
      case data: Array[Byte] => text("$" + data.length + "\r\n"); output.write(data); text("\r\n")
      case value: String => write(output, value.getBytes(UTF_8))
      case _ => throw new IllegalArgumentException("Unsupported RESP response")
    }
  }

  def line(input: InputStream): Option[String] = {
    val buffer = new ByteArrayOutputStream()
    var byte = input.read()
    while (byte != -1) {
      if (byte == 13) {
        if (input.read() != 10) throw new IOException("Invalid RESP line")
        return Some(buffer.toString(UTF_8))
      }
      buffer.write(byte); byte = input.read()
    }
    None
  }

  def read(input: InputStream): Option[List[Array[Byte]]] = line(input).map { first =>
    require(first.startsWith("*"), "Expected RESP array")
    List.fill(first.substring(1).toInt) {
      val header = line(input).getOrElse(throw new EOFException())
      require(header.startsWith("$"), "Expected bulk string")
      val size = header.substring(1).toInt
      val data = input.readNBytes(size)
      if (data.length != size || input.read() != 13 || input.read() != 10) throw new EOFException()
      data
    }
  }

  def execute(args: List[Array[Byte]], channels: mutable.Set[String]): Any = {
    val command = new String(args.head, UTF_8).toUpperCase(Locale.ROOT)
    val key = args.lift(1).map(new String(_, UTF_8)).getOrElse("")
    command match {
      case "PING" => args.lift(1).getOrElse(Simple("PONG"))
      case "ECHO" => args(1)
      case "CONFIG" =>
        val option = new String(args(2), UTF_8)
        config.get(option).map(value => List(option, value)).getOrElse(Nil)
      case "SET" => values(key) = args(2); Simple("OK")
      case "GET" => values.getOrElse(key, null)
      case "TYPE" => Simple(if (values.contains(key)) "string" else "none")
      case "INCR" =>
        val value = new String(values.getOrElse(key, "0".getBytes(UTF_8)), UTF_8).toLongOption
        value match {
          case Some(number) if number < Long.MaxValue => values(key) = (number + 1).toString.getBytes(UTF_8); number + 1
          case _ => Failure("value is not an integer or out of range")
        }
      case "WATCH" => Simple("OK")
      case "RPUSH" =>
        val items = lists.getOrElseUpdate(key, mutable.ArrayBuffer.empty)
        items ++= args.drop(2); items.size
      case "ZADD" =>
        val members = sortedSets.getOrElseUpdate(key, mutable.Map.empty)
        val member = new String(args(3), UTF_8)
        val added = if (members.contains(member)) 0 else 1
        members(member) = new String(args(2), UTF_8).toDouble; added
      case "SETBIT" =>
        val offset = new String(args(2), UTF_8).toInt
        val bit = new String(args(3), UTF_8).toInt
        if (offset < 0 || bit < 0 || bit > 1) Failure("invalid bit argument")
        else {
          val old = values.getOrElse(key, Array.emptyByteArray)
          val data = java.util.Arrays.copyOf(old, math.max(old.length, offset / 8 + 1))
          val mask = 1 << (7 - offset % 8)
          val previous = if ((data(offset / 8) & mask) == 0) 0 else 1
          data(offset / 8) = (if (bit == 1) data(offset / 8) | mask else data(offset / 8) & ~mask).toByte
          values(key) = data; previous
        }
      case "SUBSCRIBE" => channels.add(key); List("subscribe", key, channels.size)
      case "GEOADD" => 1
      case "ACL" => if (key.equalsIgnoreCase("WHOAMI")) "default" else Failure("unknown ACL command")
      case _ => Failure("unknown command")
    }
  }

  def main(args: Array[String]): Unit = {
    args.grouped(2).filter(_.length == 2).foreach(pair => config(pair(0).stripPrefix("--")) = pair(1))
    val server = new ServerSocket()
    server.setReuseAddress(true)
    server.bind(new InetSocketAddress("127.0.0.1", config("port").toInt))
    while (true) {
      val client = server.accept()
      try {
        val input = new BufferedInputStream(client.getInputStream)
        val output = new BufferedOutputStream(client.getOutputStream)
        val channels = mutable.Set.empty[String]
        var command = read(input)
        while (command.nonEmpty) {
          write(output, execute(command.get, channels)); output.flush()
          command = read(input)
        }
      } catch { case error: IOException => System.err.println(error.getMessage) }
      finally client.close()
    }
  }
}
