package main

import (
	"fmt"
	"math"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
)

type Graph map[string][]string

func readGraph(input string) Graph {
	graph := make(Graph)
	lines := strings.Split(input, "\n")
	for _, line := range lines {
		left, right, _ := strings.Cut(line, "-")
		neighs := strings.Split(right, ",")
		for _, neigh := range neighs {
			graph[left] = append(graph[left], neigh)
			graph[neigh] = append(graph[neigh], left)
		}
	}
	return graph
}

func getIndexPathAroundTheEdge(edgeLen int) []int {
	path := []int{}
	for i := range edgeLen {
		path = append(path, i)
	}

	for i := range edgeLen - 1 {
		path = append(path, edgeLen*(i+1)+edgeLen-1)
	}

	for i := range edgeLen - 1 {
		path = append(path, edgeLen*edgeLen-(i+1)-1)
	}

	for i := range edgeLen - 2 {
		path = append(path, edgeLen*edgeLen-edgeLen*(i+2))
	}

	return path
}

func populateGrid(graph Graph, firstCorner int, shouldSkipFirstEdge bool) []string {
	var corners, edges, centers []string
	edgeLen := int(math.Sqrt(float64(len(graph))))

	// fmt.Println("Number of lights", len(graph), "edge len", edgeLen)
	// for k, v := range graph {
	// 	fmt.Println(k, v)
	// }

	for k, v := range graph {
		if len(v) == 2 {
			corners = append(corners, k)
		} else if len(v) == 3 {
			edges = append(edges, k)
		} else if len(v) == 4 {
			centers = append(centers, k)
		} else {
			panic(fmt.Sprintf("unexpected number of light neighbours %d", len(v)))
		}
	}

	slices.Sort(corners)
	slices.Sort(edges)

	grid := make([]string, edgeLen*edgeLen)
	pathAround := getIndexPathAroundTheEdge(edgeLen)
	// fmt.Println(pathAround)
	grid[0] = corners[firstCorner]
	corners = append(corners[:firstCorner], corners[firstCorner+1:]...)

	// populate the border
	for i, pos := range pathAround {
		if pos == 0 {
			continue
		}
		prev := grid[pathAround[i-1]]
		if pos == edgeLen-1 || pos == edgeLen*edgeLen-1 || pos == edgeLen*(edgeLen-1) {
			// is corner
			for d, node := range corners {
				if slices.Contains(graph[prev], node) {
					grid[pos] = node
					corners = append(corners[:d], corners[d+1:]...)
					break
				}
			}
		} else {
			// is edge
			skipped := false
			for d, node := range edges {
				if slices.Contains(graph[prev], node) {
					if pos == 1 && shouldSkipFirstEdge && !skipped {
						skipped = true
						continue
					}
					grid[pos] = node
					edges = append(edges[:d], edges[d+1:]...)
					break
				}
			}
		}
	}

	// populate the content
	for c := range edgeLen - 2 {
		for r := range edgeLen - 2 {
			pos := (r+1)*edgeLen + c + 1
			prevLeft := grid[pos-1]
			prevUp := grid[pos-edgeLen]
			for d, node := range centers {
				if slices.Contains(graph[prevLeft], node) && slices.Contains(graph[prevUp], node) {
					grid[pos] = node
					centers = append(centers[:d], centers[d+1:]...)
					break
				}
			}
		}
	}

	return grid
}

func Part1(input string) string {
	graph := readGraph(input)
	grid := populateGrid(graph, 0, false)

	centerPos := len(graph) / 2
	return grid[centerPos]
}

type Point struct{ x, y int }

func validateGridForPart2(grid []string, edgeLen int) (bool, Point) {
	var p [3]Point

	for i, id := range grid {
		switch id {
		case "1":
			p[0] = Point{i / edgeLen, i % edgeLen}
		case "2":
			p[1] = Point{i / edgeLen, i % edgeLen}
		case "3":
			p[2] = Point{i / edgeLen, i % edgeLen}
		}
	}

	// The light with ID 1 goes at coordinates 47,30.
	// The light with ID 2 goes at coordinates 29,59.
	// The light with ID 3 goes at coordinates 56,35

	// The puzzle coordinate system is not the same as the grid's one.
	// We match the distance between anchor point with the expected values.
	// From that claculate the coordinate translation and apply it to 2026 light position.
	if p[0].x-p[1].x == 47-29 &&
		p[0].y-p[1].y == 30-59 &&
		p[1].x-p[2].x == 29-56 &&
		p[1].y-p[2].y == 59-35 &&
		p[2].x-p[0].x == 56-47 &&
		p[2].y-p[0].y == 35-30 {
		diff := Point{47 - p[0].x, 30 - p[0].y}
		for i, id := range grid {
			if id == "2026" {
				return true, Point{i/edgeLen + diff.x, i%edgeLen + diff.y}
			}
		}
		panic("couldn't find the 2026 node")
	}

	return false, Point{}
}

func Part2(input string) string {
	graph := readGraph(input)
	edgeLen := int(math.Sqrt(float64(len(graph))))

	// There are 4 picks for the firs corner and then 2 picks for it's right neighbour
	// these two choices determine the whole grid content.
	// We iterate over every transformation, generate the whole grid and validate it.
	for corner := range 4 {
		for _, skip := range []bool{false, true} {
			grid := populateGrid(graph, corner, skip)
			if ok, yearCoord := validateGridForPart2(grid, edgeLen); ok {
				// fmt.Printf("Match: corner=%d skipFirstEdge=%t\n", corner, skip)
				return fmt.Sprintf("%d,%d", yearCoord.x, yearCoord.y)

			}
		}
	}

	panic("failed to find a valid transformation")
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
