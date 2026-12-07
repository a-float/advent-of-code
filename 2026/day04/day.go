package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
)

func isProgramValid(program, barcode string) bool {
	for i := 0; i < len(barcode); i++ {
		x := program[i%len(program)]
		if barcode[i] != x && barcode[i] != '?' {
			return false
		}
	}
	return true
}

func generateWords(pool []rune, length int) []string {
	results := []string{}

	var backtrack func(word string)
	backtrack = func(word string) {
		if len(word) == length {
			results = append(results, word)
			return
		}
		for _, letter := range pool {
			backtrack(word + string(letter))
		}
	}

	backtrack("")
	return results
}

func solveBarcode(barcode string) int {
	counts := make(map[string]int)
	for _, r := range strings.TrimSpace(barcode) {
		counts[string(r)]++
	}

	letters := []rune{}
	for key := range counts {
		if key != "?" {
			letters = append(letters, rune(key[0]))
		}
	}

	// fmt.Println("Barcode:", barcode, "Letters:", letters, "Counts:", counts)

	if len(letters) == 0 {
		return 1
	}

	minLen := len(letters)
	maxLen := len(barcode)
	for l := minLen; l <= maxLen; l++ {
		programs := generateWords(letters, l)
		for _, program := range programs {
			if isProgramValid(program, barcode) {
				return l
			}
		}
	}
	panic("no program was valid")
}

// Brute force of every pattern using letters present in the barcode
// Too slow for part 2
func Part1(input string) int {
	lines := strings.Split(input, "\n")
	sum := 0

	for _, barcode := range lines {
		sum += solveBarcode(barcode)
	}

	return sum
}

func couldRepeatModuloN(n int, barcode string) bool {
	known := make([]byte, n)
	for i := range n {
		known[i] = '?'
	}
	for i := range barcode {
		x := barcode[i]
		if x == '?' {
			continue
		}
		if known[i%n] == '?' {
			known[i%n] = x
			continue
		}
		if known[i%n] != x {
			return false
		}
	}
	return true
}

// Much simpler and faster solution that could also be used for part 1, but I didn't come up with earlier.
func Part2(input string) int {
	bigBarcode := strings.ReplaceAll(input, "\n", "")
	for i := 1; i < len(bigBarcode); i++ {
		if couldRepeatModuloN(i, bigBarcode) {
			return i
		}
	}
	panic("failed to find a working program")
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
