<?php
$config = ['dir'=>getcwd(), 'dbfilename'=>'dump.rdb', 'appendonly'=>'no', 'appenddirname'=>'appendonlydir', 'appendfilename'=>'appendonly.aof', 'appendfsync'=>'everysec', 'port'=>'6379'];
for ($i=1; $i+1<$argc; $i+=2) $config[preg_replace('/^--/', '', $argv[$i])] = $argv[$i+1];
$values = []; $lists = []; $sortedSets = [];

function bulk($value) { return $value === null ? "$-1\r\n" : '$'.strlen($value)."\r\n".$value."\r\n"; }
function integer($value) { return ':'.$value."\r\n"; }
function readExact($client, $length) {
    $data = '';
    while (strlen($data) < $length) {
        $chunk = fread($client, $length-strlen($data));
        if ($chunk === false || $chunk === '') throw new RuntimeException('Incomplete RESP value');
        $data .= $chunk;
    }
    return $data;
}
function readCommand($client) {
    $first = fgets($client);
    if ($first === false) return null;
    if ($first[0] !== '*') throw new RuntimeException('Expected RESP array');
    $arguments = [];
    for ($i=0; $i<(int)substr($first,1); $i++) {
        $header = fgets($client);
        if ($header === false || $header[0] !== '$') throw new RuntimeException('Expected bulk string');
        $arguments[] = readExact($client, (int)substr($header,1));
        if (readExact($client,2) !== "\r\n") throw new RuntimeException('Invalid bulk terminator');
    }
    return $arguments;
}

$server = stream_socket_server('tcp://127.0.0.1:'.$config['port'], $errno, $error);
if (!$server) throw new RuntimeException($error);
while ($client = stream_socket_accept($server,-1)) {
    $channels = [];
    try {
        while (($args = readCommand($client)) !== null) {
            $key = $args[1] ?? '';
            switch (strtoupper($args[0])) {
            case 'PING': $response = count($args)>1 ? bulk($args[1]) : "+PONG\r\n"; break;
            case 'ECHO': $response = bulk($args[1]); break;
            case 'CONFIG': $response = isset($config[$args[2]]) ? "*2\r\n".bulk($args[2]).bulk($config[$args[2]]) : "*0\r\n"; break;
            case 'SET': $values[$key]=$args[2]; $response="+OK\r\n"; break;
            case 'GET': $response=bulk($values[$key] ?? null); break;
            case 'TYPE': $response=isset($values[$key]) ? "+string\r\n" : "+none\r\n"; break;
            case 'INCR':
                $text=$values[$key] ?? '0';
                $value=filter_var($text,FILTER_VALIDATE_INT);
                if ($value===false || $value===PHP_INT_MAX) $response="-ERR value is not an integer or out of range\r\n";
                else { $values[$key]=(string)($value+1); $response=integer($value+1); }
                break;
            case 'WATCH': $response="+OK\r\n"; break;
            case 'RPUSH':
                $lists[$key] ??= []; array_push($lists[$key],...array_slice($args,2));
                $response=integer(count($lists[$key])); break;
            case 'ZADD':
                $sortedSets[$key] ??= []; $added=isset($sortedSets[$key][$args[3]]) ? 0 : 1;
                $sortedSets[$key][$args[3]]=(float)$args[2]; $response=integer($added); break;
            case 'SETBIT':
                $offset=(int)$args[2]; $bit=(int)$args[3];
                if ($offset<0 || !in_array($bit,[0,1],true)) { $response="-ERR invalid bit argument\r\n"; break; }
                $data=$values[$key] ?? ''; $index=intdiv($offset,8);
                $data=str_pad($data,max(strlen($data),$index+1),"\0");
                $mask=1<<(7-$offset%8); $old=(ord($data[$index])&$mask) ? 1 : 0;
                $data[$index]=chr($bit ? ord($data[$index])|$mask : ord($data[$index])&~$mask);
                $values[$key]=$data; $response=integer($old); break;
            case 'SUBSCRIBE':
                $channels[$key]=true; $response="*3\r\n".bulk('subscribe').bulk($key).integer(count($channels)); break;
            case 'GEOADD': $response=integer(1); break;
            case 'ACL': $response=strtoupper($args[1])==='WHOAMI' ? bulk('default') : "-ERR unknown ACL command\r\n"; break;
            default: $response="-ERR unknown command\r\n";
            }
            while ($response!=='') {
                $written=fwrite($client,$response);
                if ($written===false || $written===0) throw new RuntimeException('Write failed');
                $response=substr($response,$written);
            }
        }
    } catch (RuntimeException $error) { fwrite(STDERR,$error->getMessage()."\n"); }
    finally { fclose($client); }
}
