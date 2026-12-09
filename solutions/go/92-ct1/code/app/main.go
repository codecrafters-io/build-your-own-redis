package main

import (
	"bufio"
	"fmt"
	"io"
	"log"
	"net"
	"os"
	"strconv"
	"strings"
)

func bulk(value string) string   { return fmt.Sprintf("$%d\r\n%s\r\n", len(value), value) }
func integer(value int64) string { return fmt.Sprintf(":%d\r\n", value) }

func main() {
	directory, err := os.Getwd()
	if err != nil {
		log.Fatal(err)
	}
	config := map[string]string{"dir": directory, "dbfilename": "dump.rdb", "appendonly": "no", "appenddirname": "appendonlydir", "appendfilename": "appendonly.aof", "appendfsync": "everysec", "port": "6379"}
	for i := 1; i+1 < len(os.Args); i += 2 {
		config[strings.TrimPrefix(os.Args[i], "--")] = os.Args[i+1]
	}
	values := map[string]string{}
	lists := map[string][]string{}
	sortedSets := map[string]map[string]float64{}
	listener, err := net.Listen("tcp", "127.0.0.1:"+config["port"])
	if err != nil {
		log.Fatal(err)
	}
	defer listener.Close()
	for {
		client, err := listener.Accept()
		if err != nil {
			log.Fatal(err)
		}
		func() {
			defer client.Close()
			reader := bufio.NewReader(client)
			channels := map[string]bool{}
			for {
				first, err := reader.ReadString('\n')
				if err != nil {
					return
				}
				if len(first) < 3 || first[0] != '*' {
					return
				}
				count, err := strconv.Atoi(strings.TrimSpace(first[1:]))
				if err != nil || count < 1 {
					return
				}
				args := make([]string, count)
				for i := range args {
					header, err := reader.ReadString('\n')
					if err != nil || len(header) < 3 || header[0] != '$' {
						return
					}
					size, err := strconv.Atoi(strings.TrimSpace(header[1:]))
					if err != nil || size < 0 {
						return
					}
					data := make([]byte, size+2)
					if _, err := io.ReadFull(reader, data); err != nil {
						return
					}
					if string(data[size:]) != "\r\n" {
						return
					}
					args[i] = string(data[:size])
				}
				response := "-ERR unknown command\r\n"
				command := strings.ToUpper(args[0])
				switch {
				case command == "PING":
					response = "+PONG\r\n"
					if len(args) > 1 {
						response = bulk(args[1])
					}
				case command == "ECHO" && len(args) == 2:
					response = bulk(args[1])
				case command == "CONFIG" && len(args) == 3 && strings.EqualFold(args[1], "GET"):
					response = "*0\r\n"
					if value, ok := config[args[2]]; ok {
						response = "*2\r\n" + bulk(args[2]) + bulk(value)
					}
				case command == "SET" && len(args) >= 3:
					values[args[1]] = args[2]
					response = "+OK\r\n"
				case command == "GET" && len(args) == 2:
					response = "$-1\r\n"
					if value, ok := values[args[1]]; ok {
						response = bulk(value)
					}
				case command == "TYPE" && len(args) == 2:
					response = "+none\r\n"
					if _, ok := values[args[1]]; ok {
						response = "+string\r\n"
					}
				case command == "INCR" && len(args) == 2:
					text, ok := values[args[1]]
					if !ok {
						text = "0"
					}
					value, err := strconv.ParseInt(text, 10, 64)
					response = "-ERR value is not an integer or out of range\r\n"
					if err == nil && value < 9223372036854775807 {
						value++
						values[args[1]] = strconv.FormatInt(value, 10)
						response = integer(value)
					}
				case command == "WATCH" && len(args) >= 2:
					response = "+OK\r\n"
				case command == "RPUSH" && len(args) >= 3:
					lists[args[1]] = append(lists[args[1]], args[2:]...)
					response = integer(int64(len(lists[args[1]])))
				case command == "ZADD" && len(args) == 4:
					score, err := strconv.ParseFloat(args[2], 64)
					response = "-ERR invalid score\r\n"
					if err == nil {
						members := sortedSets[args[1]]
						if members == nil {
							members = map[string]float64{}
							sortedSets[args[1]] = members
						}
						added := int64(1)
						if _, ok := members[args[3]]; ok {
							added = 0
						}
						members[args[3]] = score
						response = integer(added)
					}
				case command == "SETBIT" && len(args) == 4:
					offset, err := strconv.Atoi(args[2])
					response = "-ERR invalid bit argument\r\n"
					if err == nil && offset >= 0 && (args[3] == "0" || args[3] == "1") {
						data := []byte(values[args[1]])
						if len(data) <= offset/8 {
							data = append(data, make([]byte, offset/8+1-len(data))...)
						}
						mask := byte(1 << (7 - offset%8))
						old := int64(0)
						if data[offset/8]&mask != 0 {
							old = 1
						}
						if args[3] == "1" {
							data[offset/8] |= mask
						} else {
							data[offset/8] &= ^mask
						}
						values[args[1]] = string(data)
						response = integer(old)
					}
				case command == "SUBSCRIBE" && len(args) == 2:
					channels[args[1]] = true
					response = "*3\r\n" + bulk("subscribe") + bulk(args[1]) + integer(int64(len(channels)))
				case command == "GEOADD" && len(args) == 5:
					response = integer(1)
				case command == "ACL" && len(args) == 2 && strings.EqualFold(args[1], "WHOAMI"):
					response = bulk("default")
				}
				if _, err := io.WriteString(client, response); err != nil {
					return
				}
			}
		}()
	}
}
