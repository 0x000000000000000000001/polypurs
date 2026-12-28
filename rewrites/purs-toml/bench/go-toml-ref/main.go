package main

import (
	"fmt"
	"os"
	"strconv"

	toml "github.com/pelletier/go-toml/v2"
)

func main() {
	if len(os.Args) < 3 {
		fmt.Fprintf(os.Stderr, "Usage: go-toml-ref <bench|roundtrip> <file> [iters]\n")
		os.Exit(2)
	}
	mode := os.Args[1]
	path := os.Args[2]
	raw, err := os.ReadFile(path)
	if err != nil {
		fmt.Fprintf(os.Stderr, "read error: %v\n", err)
		os.Exit(1)
	}
	if mode == "roundtrip" {
		var doc map[string]any
		if err := toml.Unmarshal(raw, &doc); err != nil {
			fmt.Fprintf(os.Stderr, "unmarshal error: %v\n", err)
			os.Exit(1)
		}
		out, err := toml.Marshal(doc)
		if err != nil {
			fmt.Fprintf(os.Stderr, "marshal error: %v\n", err)
			os.Exit(1)
		}
		os.Stdout.Write(out)
		return
	}
	if mode == "bench" {
		iters := 100
		if len(os.Args) >= 4 {
			if n, err := strconv.Atoi(os.Args[3]); err == nil && n > 0 {
				iters = n
			}
		}
		checksum := 0
		for i := 0; i < iters; i++ {
			var doc map[string]any
			if err := toml.Unmarshal(raw, &doc); err != nil {
				fmt.Fprintf(os.Stderr, "unmarshal error: %v\n", err)
				os.Exit(1)
			}
			out, err := toml.Marshal(doc)
			if err != nil {
				fmt.Fprintf(os.Stderr, "marshal error: %v\n", err)
				os.Exit(1)
			}
			checksum += len(out)
		}
		fmt.Printf("checksum=%d\n", checksum)
		return
	}
	fmt.Fprintf(os.Stderr, "Unknown mode: %s\n", mode)
	os.Exit(2)
}
