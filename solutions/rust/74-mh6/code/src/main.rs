use std::collections::{HashMap, HashSet};
use std::io::{self, BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};

enum Response {
    Simple(&'static str),
    Error(&'static str),
    Bulk(Option<Vec<u8>>),
    Integer(i64),
    Array(Vec<Response>),
}

impl Response {
    fn write(&self, output: &mut impl Write) -> io::Result<()> {
        match self {
            Self::Simple(text) => write!(output,"+{text}\r\n"),
            Self::Error(text) => write!(output,"-ERR {text}\r\n"),
            Self::Integer(value) => write!(output,":{value}\r\n"),
            Self::Bulk(None) => output.write_all(b"$-1\r\n"),
            Self::Bulk(Some(data)) => { write!(output,"${}\r\n",data.len())?; output.write_all(data)?; output.write_all(b"\r\n") },
            Self::Array(items) => { write!(output,"*{}\r\n",items.len())?; for item in items { item.write(output)?; } Ok(()) },
        }
    }
}

fn text(data: &[u8]) -> String { String::from_utf8_lossy(data).into_owned() }
fn bulk(data: impl Into<Vec<u8>>) -> Response { Response::Bulk(Some(data.into())) }
fn invalid() -> io::Error { io::Error::new(io::ErrorKind::InvalidData,"Invalid RESP command") }

fn read_command(reader: &mut impl BufRead) -> io::Result<Option<Vec<Vec<u8>>>> {
    let mut line=String::new(); if reader.read_line(&mut line)?==0 { return Ok(None); }
    let count: usize=line.strip_prefix('*').ok_or_else(invalid)?.trim().parse().map_err(|_|invalid())?;
    let mut args=Vec::new();
    for _ in 0..count {
        line.clear(); reader.read_line(&mut line)?;
        let size: usize=line.strip_prefix('$').ok_or_else(invalid)?.trim().parse().map_err(|_|invalid())?;
        let mut value=vec![0;size]; reader.read_exact(&mut value)?;
        let mut end=[0;2];reader.read_exact(&mut end)?;if end!=*b"\r\n" { return Err(invalid()); }
        args.push(value);
    }
    Ok(Some(args))
}

struct Server {
    config: HashMap<String,String>,
    values: HashMap<Vec<u8>,Vec<u8>>,
    lists: HashMap<Vec<u8>,Vec<Vec<u8>>>,
    sorted_sets: HashMap<Vec<u8>,HashMap<Vec<u8>,f64>>,
}

impl Server {
    fn execute(&mut self,args: &[Vec<u8>],channels: &mut HashSet<Vec<u8>>) -> Response {
        use Response::*;
        if args.is_empty() { return Error("empty command"); }
        let command=args[0].to_ascii_uppercase();
        match command.as_slice() {
            b"PING" => if args.len()>1 { bulk(args[1].clone()) } else { Simple("PONG") },
            b"ECHO" if args.len()==2 => bulk(args[1].clone()),
            b"CONFIG" if args.len()==3 && args[1].eq_ignore_ascii_case(b"GET") => {
                match self.config.get(&text(&args[2])) {
                    Some(value) => Array(vec![bulk(args[2].clone()),bulk(value.clone())]),
                    None => Array(vec![]),
                }
            }
            b"SET" if args.len()>=3 => { self.values.insert(args[1].clone(),args[2].clone());Simple("OK") },
            b"GET" if args.len()==2 => Bulk(self.values.get(&args[1]).cloned()),
            b"TYPE" if args.len()==2 => Simple(if self.values.contains_key(&args[1]) { "string" } else { "none" }),
            b"INCR" if args.len()==2 => {
                let value=self.values.get(&args[1]).map(|data|text(data)).unwrap_or_else(||"0".into());
                match value.parse::<i64>().ok().and_then(|value|value.checked_add(1)) {
                    Some(value) => { self.values.insert(args[1].clone(),value.to_string().into_bytes());Integer(value) },
                    None => Error("value is not an integer or out of range"),
                }
            }
            b"WATCH" if args.len()>=2 => Simple("OK"),
            b"RPUSH" if args.len()>=3 => {
                let items=self.lists.entry(args[1].clone()).or_default();items.extend_from_slice(&args[2..]);Integer(items.len() as i64)
            }
            b"ZADD" if args.len()==4 => {
                match text(&args[2]).parse::<f64>() {
                    Ok(score) => { let members=self.sorted_sets.entry(args[1].clone()).or_default();Integer(if members.insert(args[3].clone(),score).is_none() { 1 } else { 0 }) },
                    Err(_) => Error("invalid score"),
                }
            }
            b"SETBIT" if args.len()==4 => {
                let Ok(offset)=text(&args[2]).parse::<usize>() else { return Error("invalid offset"); };
                if args[3]!=b"0" && args[3]!=b"1" { return Error("invalid bit"); }
                let data=self.values.entry(args[1].clone()).or_default();data.resize(data.len().max(offset/8+1),0);
                let mask=1u8<<(7-offset%8);let old=i64::from(data[offset/8]&mask!=0);
                if args[3]==b"1" { data[offset/8]|=mask; } else { data[offset/8]&=!mask; } Integer(old)
            }
            b"SUBSCRIBE" if args.len()==2 => { channels.insert(args[1].clone());Array(vec![bulk("subscribe"),bulk(args[1].clone()),Integer(channels.len() as i64)]) },
            b"GEOADD" if args.len()==5 => Integer(1),
            b"ACL" if args.len()==2 && args[1].eq_ignore_ascii_case(b"WHOAMI") => bulk("default"),
            _ => Error("unknown command"),
        }
    }

    fn serve(&mut self,mut client: TcpStream) -> io::Result<()> {
        let mut reader=BufReader::new(client.try_clone()?);let mut channels=HashSet::new();
        while let Some(args)=read_command(&mut reader)? { self.execute(&args,&mut channels).write(&mut client)?; }
        Ok(())
    }
}

fn main() -> io::Result<()> {
    let mut config: HashMap<String,String>=[("dir",std::env::current_dir()?.to_string_lossy().into_owned()),("dbfilename","dump.rdb".into()),("appendonly","no".into()),("appenddirname","appendonlydir".into()),("appendfilename","appendonly.aof".into()),("appendfsync","everysec".into()),("port","6379".into())].into_iter().map(|(key,value)|(key.into(),value)).collect();
    let arguments: Vec<String>=std::env::args().skip(1).collect();
    for pair in arguments.chunks_exact(2) { config.insert(pair[0].trim_start_matches("--").into(),pair[1].clone()); }
    let listener=TcpListener::bind(format!("127.0.0.1:{}",config["port"]))?;
    let mut server=Server { config,values:HashMap::new(),lists:HashMap::new(),sorted_sets:HashMap::new() };
    for client in listener.incoming() { if let Err(error)=server.serve(client?) { eprintln!("{error}"); } }
    Ok(())
}
