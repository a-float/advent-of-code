package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strconv"
	"strings"
)

func readCommands(input string) []Command {
	buttons := strings.Split(strings.TrimSpace(input), " ")
	commands := []Command{}

	for _, button := range buttons {
		var com Command
		switch {
		case strings.Contains(button, "[*"):
			com = CommandMult{Value: int(button[2] - '0')}
		case strings.Contains(button, "[/"):
			com = CommandDiv{Value: int(button[2] - '0')}
		case strings.Contains(button, "->"):
			com = CommandReplace{From: int(button[1] - '0'), To: int(button[4] - '0')}
		case strings.Contains(button, "[oct]"):
			com = CommandOctal{}
		case strings.Contains(button, "[bksp]"):
			com = CommandPop{}
		default:
			com = CommandAppend{Value: int(button[1] - '0')}
		}
		commands = append(commands, com)
	}
	return commands
}

func applyCommand(command Command, display string) string {
	execute := func() string {
		switch com := command.(type) {
		case CommandAppend:
			if display == "0" {
				return fmt.Sprintf("%d", com.Value)
			}
			return display + fmt.Sprintf("%d", com.Value)
		case CommandMult:
			val, _ := strconv.Atoi(display)
			return fmt.Sprintf("%d", val*com.Value)
		case CommandDiv:
			val, _ := strconv.Atoi(display)
			return fmt.Sprintf("%d", val/com.Value)
		case CommandReplace:
			return strings.ReplaceAll(display, strconv.Itoa(com.From), strconv.Itoa(com.To))
		case CommandOctal:
			val, _ := strconv.Atoi(display)
			return fmt.Sprintf("%o", val)
		case CommandPop:
			if len(display) == 1 {
				return "0"
			}
			return display[:len(display)-1]
		default:
			panic("unknown command")
		}
	}

	newDisplay := execute()
	if len(newDisplay) > 4 {
		return display
	}
	return newDisplay
}

func Part1(input string) int {
	commands := readCommands(input)
	seen := map[string]bool{}

	for _, command1 := range commands {
		res1 := applyCommand(command1, "0")
		for _, command2 := range commands {
			res2 := applyCommand(command2, res1)
			for _, command3 := range commands {
				res3 := applyCommand(command3, res2)
				seen[res3] = true
			}
		}
	}

	sum := 0
	for key := range seen {
		num, _ := strconv.Atoi(key)
		sum += num
	}

	return sum
}

func Part2(input string) int {
	commands := readCommands(input)
	seen := map[string]bool{}
	stack := []string{"0"}

	var display string
	for len(stack) > 0 {
		display, stack = stack[0], stack[1:]

		seen[display] = true

		for _, command := range commands {
			newDisplay := applyCommand(command, display)
			if seen[newDisplay] {
				continue
			}
			stack = append(stack, newDisplay)
		}
	}

	sum := 0
	for key := range seen {
		num, _ := strconv.Atoi(key)
		sum += num
	}

	return sum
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
