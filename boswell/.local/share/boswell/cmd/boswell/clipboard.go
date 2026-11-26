package main

import (
	"os/exec"
	"strings"

	tea "charm.land/bubbletea/v2"
)

// copyCommands are tried in order. A system clipboard tool works in every
// terminal; the OSC 52 escape is the fallback for plain ssh sessions, where
// no tool can reach the user's clipboard.
var copyCommands = [][]string{
	{"pbcopy"},
	{"wl-copy"},
	{"xclip", "-selection", "clipboard"},
	{"xsel", "--clipboard", "--input"},
}

func copyToClipboard(s string) tea.Cmd {
	for _, c := range copyCommands {
		path, err := exec.LookPath(c[0])
		if err != nil {
			continue
		}
		cmd := exec.Command(path, c[1:]...)
		cmd.Stdin = strings.NewReader(s)
		if cmd.Run() == nil {
			return nil
		}
	}
	return tea.SetClipboard(s)
}
