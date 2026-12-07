package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
)

type point struct {
	x int
	y int
}

func parseTrees(input string) map[point]bool {
	trees := make(map[point]bool)
	for y, row := range strings.Split(strings.TrimSpace(input), "\n") {
		for x := range row {
			if row[x] == '#' {
				trees[point{x: x, y: y}] = true
			}
		}
	}
	return trees
}

func findSquares(trees map[point]bool) int {
	squares := 0
	for a := range trees {
		for b := range trees {
			if a.x < b.x && a.y < b.y && b.x-a.x == b.y-a.y &&
				trees[point{a.x, b.y}] && trees[point{b.x, a.y}] {
				squares++
			}
		}
	}
	return squares
}

func findRotatedSquares(trees map[point]bool) int {
	rotate := func(p point) point { return point{x: p.y, y: -p.x} }
	add := func(a, b point) point { return point{x: a.x + b.x, y: a.y + b.y} }
	squares := 0
	for a := range trees {
		for b := range trees {
			if a == b {
				continue
			}
			ab := point{x: b.x - a.x, y: b.y - a.y}
			bc := rotate(ab)
			c := add(b, bc)
			d := add(c, rotate(bc))
			if add(d, rotate(rotate(bc))) == a && trees[c] && trees[d] {
				squares++
			}
		}
	}
	return squares / 4
}

func Part1(input string) int { return findSquares(parseTrees(input)) }

func Part2(input string) int { return findRotatedSquares(parseTrees(input)) }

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
