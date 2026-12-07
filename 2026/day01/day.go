package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"sort"
	"strconv"
	"strings"
)

type kv struct {
	key   int
	count int
}

func Part1(input string) int {
	counts := make(map[int]int)
	for _, line := range strings.Fields(input) {
		n, err := strconv.Atoi(line)
		if err != nil {
			panic(err)
		}
		counts[n]++
	}

	keys := make([]kv, 0, len(counts))
	for key, count := range counts {
		keys = append(keys, kv{key, count})
	}
	sort.Slice(keys, func(i, j int) bool {
		if keys[i].count == keys[j].count {
			return keys[i].key < keys[j].key
		}
		return keys[i].count > keys[j].count
	})

	product := 1
	for _, item := range keys[:3] {
		product *= item.key
	}
	return product
}

func Part2(input string) int {
	counts := make(map[int]int)
	for _, line := range strings.Fields(input) {
		n, err := strconv.Atoi(line)
		if err != nil {
			panic(err)
		}
		counts[n]++
	}

	keys := make([]kv, 0, len(counts))
	for key, count := range counts {
		keys = append(keys, kv{key, count})
	}
	sort.Slice(keys, func(i, j int) bool {
		if keys[i].count == keys[j].count {
			return keys[i].key < keys[j].key
		}
		return keys[i].count < keys[j].count
	})

	product := 1
	for _, item := range keys[:3] {
		product *= item.key
	}
	return product
}

func main() {
	_, filename, _, _ := runtime.Caller(0)
	dir := filepath.Dir(filename)
	input, err := os.ReadFile(filepath.Join(dir, "input.txt"))
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	fmt.Println("Part I:", Part1(string(input)))
	fmt.Println("Part II:", Part2(string(input)))
}
