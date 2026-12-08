// Command boswell browses and searches old Claude Code, Codex, pi and
// Antigravity sessions.
//
//	boswell                   open the interactive browser
//	boswell ls [-n N] [-a AGENT] [--json]   list sessions, newest first
//	boswell search <words>    list sessions whose text contains every word
//	boswell cat <id|path>     print one session as plain text or JSON
package main

import (
	"fmt"
	"os"

	"github.com/khinshankhan/boswell/cli"
	"github.com/khinshankhan/boswell/tui"
)

func main() {
	if err := run(os.Args[1:]); err != nil {
		fmt.Fprintln(os.Stderr, "boswell:", err)
		os.Exit(1)
	}
}

func run(args []string) error {
	home, err := os.UserHomeDir()
	if err != nil {
		return err
	}
	if len(args) == 0 {
		return tui.Run(home)
	}
	return cli.Run(home, args)
}
