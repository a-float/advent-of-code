package main

type Command interface {
	isCommand()
}

type CommandAppend struct {
	Value int
}

func (CommandAppend) isCommand() {}

type CommandMult struct {
	Value int
}

func (CommandMult) isCommand() {}

type CommandDiv struct {
	Value int
}

func (CommandDiv) isCommand() {}

type CommandReplace struct {
	From int
	To   int
}

func (CommandReplace) isCommand() {}

type CommandOctal struct{}

func (CommandOctal) isCommand() {}

type CommandPop struct{}

func (CommandPop) isCommand() {}
