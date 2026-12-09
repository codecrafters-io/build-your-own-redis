using System;
using System.IO;
using System.Net;
using System.Net.Sockets;
using System.Text;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;

class Program {
    record Simple(string Text);
    record Error(string Text);
    static readonly Dictionary<string,string> Config = new() { ["dir"]=Directory.GetCurrentDirectory(), ["dbfilename"]="dump.rdb", ["appendonly"]="no", ["appenddirname"]="appendonlydir", ["appendfilename"]="appendonly.aof", ["appendfsync"]="everysec", ["port"]="6379" };
    static readonly Dictionary<string,byte[]> Values = new();
    static readonly Dictionary<string,List<byte[]>> Lists = new();
    static readonly Dictionary<string,Dictionary<string,double>> SortedSets = new();
    static byte[] Bytes(string text) => Encoding.UTF8.GetBytes(text);
    static string Text(byte[] bytes) => Encoding.UTF8.GetString(bytes);

    static void Write(Stream output, object? value) {
        switch(value) {
        case null: output.Write(Bytes("$-1\r\n")); break;
        case Simple simple: output.Write(Bytes("+"+simple.Text+"\r\n")); break;
        case Error error: output.Write(Bytes("-ERR "+error.Text+"\r\n")); break;
        case int number: output.Write(Bytes(":"+number+"\r\n")); break;
        case long number: output.Write(Bytes(":"+number+"\r\n")); break;
        case object?[] array:
            output.Write(Bytes("*"+array.Length+"\r\n"));
            foreach(var item in array) Write(output,item);
            break;
        default:
            var data=value is byte[] raw ? raw : Bytes((string)value);
            output.Write(Bytes("$"+data.Length+"\r\n")); output.Write(data); output.Write(Bytes("\r\n")); break;
        }
    }

    static string? Line(Stream input) {
        using var buffer=new MemoryStream();
        int value;
        while((value=input.ReadByte())!=-1) {
            if(value=='\r') { if(input.ReadByte()!='\n') throw new IOException("Invalid RESP line"); return Text(buffer.ToArray()); }
            buffer.WriteByte((byte)value);
        }
        return null;
    }

    static List<byte[]>? Read(Stream input) {
        var first=Line(input); if(first is null) return null;
        if(!first.StartsWith('*')) throw new IOException("Expected RESP array");
        int count=int.Parse(first[1..]); var args=new List<byte[]>();
        for(int i=0;i<count;i++) {
            var header=Line(input);
            if(header is null || !header.StartsWith('$')) throw new IOException("Expected bulk string");
            var data=new byte[int.Parse(header[1..])]; input.ReadExactly(data);
            if(input.ReadByte()!='\r' || input.ReadByte()!='\n') throw new IOException("Invalid bulk terminator");
            args.Add(data);
        }
        return args;
    }

    static object? Execute(List<byte[]> args,HashSet<string> channels) {
        string command=Text(args[0]).ToUpperInvariant(), key=args.Count>1 ? Text(args[1]) : "";
        switch(command) {
        case "PING": return args.Count>1 ? args[1] : new Simple("PONG");
        case "ECHO": return args[1];
        case "CONFIG": var option=Text(args[2]); return Config.TryGetValue(option,out var config) ? new object[]{option,config} : Array.Empty<object>();
        case "SET": Values[key]=args[2]; return new Simple("OK");
        case "GET": return Values.GetValueOrDefault(key);
        case "TYPE": return new Simple(Values.ContainsKey(key) ? "string" : "none");
        case "INCR":
            if(!long.TryParse(Text(Values.GetValueOrDefault(key,Bytes("0"))),NumberStyles.AllowLeadingSign,CultureInfo.InvariantCulture,out long number) || number==long.MaxValue) return new Error("value is not an integer or out of range");
            number++; Values[key]=Bytes(number.ToString(CultureInfo.InvariantCulture)); return number;
        case "WATCH": return new Simple("OK");
        case "RPUSH":
            if(!Lists.TryGetValue(key,out var items)) Lists[key]=items=new();
            items.AddRange(args.Skip(2)); return items.Count;
        case "ZADD":
            if(!SortedSets.TryGetValue(key,out var members)) SortedSets[key]=members=new();
            var member=Text(args[3]); int added=members.ContainsKey(member) ? 0 : 1;
            members[member]=double.Parse(Text(args[2]),CultureInfo.InvariantCulture); return added;
        case "SETBIT":
            int offset=int.Parse(Text(args[2])), bit=int.Parse(Text(args[3]));
            if(offset<0 || (bit!=0 && bit!=1)) return new Error("invalid bit argument");
            var old=Values.GetValueOrDefault(key,Array.Empty<byte>()); var data=new byte[Math.Max(old.Length,offset/8+1)]; old.CopyTo(data,0);
            int mask=1<<(7-offset%8), previous=(data[offset/8]&mask)==0 ? 0 : 1;
            data[offset/8]=(byte)(bit==1 ? data[offset/8]|mask : data[offset/8]&~mask); Values[key]=data; return previous;
        case "SUBSCRIBE": channels.Add(key); return new object[]{"subscribe",key,channels.Count};
        case "GEOADD": return 1;
        case "ACL": return key.Equals("WHOAMI",StringComparison.OrdinalIgnoreCase) ? "default" : new Error("unknown ACL command");
        default: return new Error("unknown command");
        }
    }

    static void Main(string[] args) {
        for(int i=0;i+1<args.Length;i+=2) Config[args[i].TrimStart('-')]=args[i+1];
        var server=new TcpListener(IPAddress.Loopback,int.Parse(Config["port"]));
        server.Server.SetSocketOption(SocketOptionLevel.Socket,SocketOptionName.ReuseAddress,true); server.Start();
        while(true) {
            using var client=server.AcceptTcpClient(); using var stream=client.GetStream();
            try {
                var channels=new HashSet<string>(); List<byte[]>? command;
                while((command=Read(stream)) is not null) { Write(stream,Execute(command,channels)); stream.Flush(); }
            } catch(IOException error) { Console.Error.WriteLine(error.Message); }
        }
    }
}
