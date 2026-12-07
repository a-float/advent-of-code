package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
)

const pattern = "roygbv"

func runProgram(program string) int {
	pos := 0
	for _, c := range program {
		pos++
		for pattern[pos%len(pattern)] != byte(c) {
			pos++
		}
	}
	return pos
}

func Part1(input string) int {
	return runProgram(strings.TrimSpace(input))
}

func Part2(input string) int {
	counts := make(map[rune]int)
	for _, c := range strings.TrimSpace(input) {
		counts[c]++
	}

	var longest strings.Builder
	for _, c := range "rvbgyo" {
		for i := 0; i < counts[c]; i++ {
			longest.WriteRune(c)
		}
	}
	return runProgram(longest.String())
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
