package main

import (
	"bytes"
	"encoding/csv"
	"encoding/json"
	"fmt"
	"io"
	"os"
	"strconv"
)

func configureReader(r *csv.Reader, mode string) {
	switch mode {
	case "strict":
		r.LazyQuotes = false
		r.FieldsPerRecord = 0
	case "strict-flex":
		r.LazyQuotes = false
		r.FieldsPerRecord = -1
	case "lazy-flex":
		r.LazyQuotes = true
		r.FieldsPerRecord = -1
	case "semi":
		r.Comma = ';'
		r.FieldsPerRecord = -1
	case "tsv":
		r.Comma = '\t'
		r.FieldsPerRecord = -1
	case "comment":
		r.Comment = '#'
		r.FieldsPerRecord = -1
	case "semi-comment":
		r.Comma = ';'
		r.Comment = '#'
		r.FieldsPerRecord = -1
	default:
		r.FieldsPerRecord = -1
	}
}

func main() {
	if len(os.Args) < 3 {
		fmt.Fprintln(os.Stderr, "usage: go_oracle <mode|bench> <file> [iters]")
		os.Exit(2)
	}
	cmd := os.Args[1]
	path := os.Args[2]

	data, err := os.ReadFile(path)
	if err != nil {
		fmt.Fprintf(os.Stderr, "read error: %v\n", err)
		os.Exit(1)
	}

	if cmd == "bench" {
		iters := 10
		if len(os.Args) >= 4 {
			if n, err := strconv.Atoi(os.Args[3]); err == nil && n > 0 {
				iters = n
			}
		}
		totalFields := 0
		for i := 0; i < iters; i++ {
			r := csv.NewReader(bytes.NewReader(data))
			r.FieldsPerRecord = -1
			for {
				rec, err := r.Read()
				if err == io.EOF {
					break
				}
				if err != nil {
					fmt.Fprintf(os.Stderr, "parse error: %v\n", err)
					os.Exit(1)
				}
				totalFields += len(rec)
			}
		}
		fmt.Printf("GO BENCH OK: iters=%d fields=%d\n", iters, totalFields)
		return
	}

	r := csv.NewReader(bytes.NewReader(data))
	configureReader(r, cmd)
	records, err := r.ReadAll()
	if err != nil {
		fmt.Printf("ERROR: %v\n", err)
		os.Exit(1)
	}
	if records == nil {
		records = [][]string{}
	}
	var buf bytes.Buffer
	enc := json.NewEncoder(&buf)
	enc.SetEscapeHTML(false)
	if err := enc.Encode(records); err != nil {
		fmt.Fprintf(os.Stderr, "json error: %v\n", err)
		os.Exit(1)
	}
	fmt.Print(buf.String())
}
