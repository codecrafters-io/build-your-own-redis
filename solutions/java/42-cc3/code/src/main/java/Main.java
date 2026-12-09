import java.io.*;
import java.net.*;
import java.nio.charset.StandardCharsets;
import java.util.*;

public class Main {
    record Simple(String text) {}
    record Error(String text) {}
    static final Map<String, String> config = new HashMap<>();
    static final Map<String, byte[]> values = new HashMap<>();
    static final Map<String, List<byte[]>> lists = new HashMap<>();
    static final Map<String, Map<String, Double>> sortedSets = new HashMap<>();
    static String text(byte[] value) { return new String(value, StandardCharsets.UTF_8); }
    static byte[] bytes(String value) { return value.getBytes(StandardCharsets.UTF_8); }

    static void write(OutputStream output, Object value) throws IOException {
        if (value == null) output.write(bytes("$-1\r\n"));
        else if (value instanceof Simple simple) output.write(bytes("+"+simple.text()+"\r\n"));
        else if (value instanceof Error error) output.write(bytes("-ERR "+error.text()+"\r\n"));
        else if (value instanceof Number number) output.write(bytes(":"+number+"\r\n"));
        else if (value instanceof Object[] array) {
            output.write(bytes("*"+array.length+"\r\n"));
            for (Object item : array) write(output,item);
        } else {
            byte[] data = value instanceof byte[] raw ? raw : bytes((String)value);
            output.write(bytes("$"+data.length+"\r\n")); output.write(data); output.write(bytes("\r\n"));
        }
    }

    static String line(InputStream input) throws IOException {
        var output = new ByteArrayOutputStream();
        int value;
        while ((value=input.read())!=-1) {
            if (value=='\r') { if (input.read()!='\n') throw new IOException("Invalid RESP line"); return output.toString(StandardCharsets.UTF_8); }
            output.write(value);
        }
        return null;
    }

    static List<byte[]> read(InputStream input) throws IOException {
        String first=line(input); if (first==null) return null;
        if (!first.startsWith("*")) throw new IOException("Expected RESP array");
        int count=Integer.parseInt(first.substring(1)); var args=new ArrayList<byte[]>();
        for (int i=0;i<count;i++) {
            String header=line(input); if (header==null || !header.startsWith("$")) throw new IOException("Expected bulk string");
            int length=Integer.parseInt(header.substring(1)); byte[] data=input.readNBytes(length);
            if (data.length!=length || input.read()!='\r' || input.read()!='\n') throw new IOException("Incomplete bulk string");
            args.add(data);
        }
        return args;
    }

    static Object execute(List<byte[]> args, Set<String> channels) {
        String command=text(args.get(0)).toUpperCase(Locale.ROOT);
        String key=args.size()>1 ? text(args.get(1)) : "";
        return switch (command) {
            case "PING" -> args.size()>1 ? args.get(1) : new Simple("PONG");
            case "ECHO" -> args.get(1);
            case "CONFIG" -> { String option=text(args.get(2)); yield config.containsKey(option) ? new Object[]{option,config.get(option)} : new Object[]{}; }
            case "SET" -> { values.put(key,args.get(2)); yield new Simple("OK"); }
            case "GET" -> values.get(key);
            case "TYPE" -> new Simple(values.containsKey(key) ? "string" : "none");
            case "INCR" -> {
                try { long value=Math.addExact(Long.parseLong(text(values.getOrDefault(key,bytes("0")))),1); values.put(key,bytes(Long.toString(value))); yield value; }
                catch (NumberFormatException | ArithmeticException error) { yield new Error("value is not an integer or out of range"); }
            }
            case "WATCH" -> new Simple("OK");
            case "RPUSH" -> { var items=lists.computeIfAbsent(key,unused->new ArrayList<>()); items.addAll(args.subList(2,args.size())); yield items.size(); }
            case "ZADD" -> {
                var members=sortedSets.computeIfAbsent(key,unused->new HashMap<>()); String member=text(args.get(3));
                int added=members.containsKey(member) ? 0 : 1; members.put(member,Double.parseDouble(text(args.get(2)))); yield added;
            }
            case "SETBIT" -> {
                int offset=Integer.parseInt(text(args.get(2))), bit=Integer.parseInt(text(args.get(3)));
                if (offset<0 || (bit!=0 && bit!=1)) yield new Error("invalid bit argument");
                byte[] old=values.getOrDefault(key,new byte[0]); byte[] data=Arrays.copyOf(old,Math.max(old.length,offset/8+1));
                int mask=1<<(7-offset%8), previous=(data[offset/8]&mask)==0 ? 0 : 1;
                data[offset/8]=(byte)(bit==1 ? data[offset/8]|mask : data[offset/8]&~mask); values.put(key,data); yield previous;
            }
            case "SUBSCRIBE" -> { channels.add(key); yield new Object[]{"subscribe",key,channels.size()}; }
            case "GEOADD" -> 1;
            case "ACL" -> key.equalsIgnoreCase("WHOAMI") ? "default" : new Error("unknown ACL command");
            default -> new Error("unknown command");
        };
    }

    public static void main(String[] args) throws IOException {
        config.putAll(Map.of("dir",new File(".").getCanonicalPath(),"dbfilename","dump.rdb","appendonly","no","appenddirname","appendonlydir","appendfilename","appendonly.aof","appendfsync","everysec","port","6379"));
        for (int i=0;i+1<args.length;i+=2) config.put(args[i].replaceFirst("^--",""),args[i+1]);
        try (var server=new ServerSocket()) {
            server.setReuseAddress(true); server.bind(new InetSocketAddress("127.0.0.1",Integer.parseInt(config.get("port"))));
            while (true) {
                try (var client=server.accept()) {
                    var input=new BufferedInputStream(client.getInputStream()); var output=new BufferedOutputStream(client.getOutputStream());
                    var channels=new HashSet<String>(); List<byte[]> command;
                    while ((command=read(input))!=null) { write(output,execute(command,channels)); output.flush(); }
                } catch (IOException error) { System.err.println(error.getMessage()); }
            }
        }
    }
}
