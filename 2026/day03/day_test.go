package main

import "testing"

func TestPart1(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  int
	}{
		{"axis-aligned square", "##\n##", 1},
		{"larger square", "#.#\n...\n#.#", 1},
		{"no trees", "...\n...", 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := Part1(tt.input); got != tt.want {
				t.Errorf("Part1() = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestPart2(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  int
	}{
		{"axis-aligned square", "##\n##", 1},
		{"rotated square", "#.#\n.#.\n#.#", 1},
		{"no trees", "...\n...", 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := Part2(tt.input); got != tt.want {
				t.Errorf("Part2() = %d, want %d", got, tt.want)
			}
		})
	}
}
