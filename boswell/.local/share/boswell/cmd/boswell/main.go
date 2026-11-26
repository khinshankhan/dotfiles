// Command boswell reads old Claude Code, Codex and pi sessions.
//
//	boswell ls          list every session, newest first
//	boswell cat <path>  print one session as plain text
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"

	tea "charm.land/bubbletea/v2"
	"github.com/khinshankhan/boswell/session"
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
		final, err := tea.NewProgram(newModel(home)).Run()
		if err != nil {
			return err
		}
		if fm, ok := final.(model); ok && fm.resume != "" {
			fmt.Println(fm.resume)
		}
		return nil
	}
	switch args[0] {
	case "ls":
		infos, err := session.Discover(session.DefaultRoots(home))
		if err != nil {
			return err
		}
		for _, in := range infos {
			fmt.Printf("%s  %-6s  %-40s  %s\n", in.Modified.Local().Format("2006-01-02 15:04"), in.Source, strings.Replace(in.CWD, home, "~", 1), in.Title)
		}
		return nil
	case "cat":
		if len(args) != 2 {
			return fmt.Errorf("usage: boswell cat <path>")
		}
		path, err := filepath.Abs(args[1])
		if err != nil {
			return err
		}
		info := session.Info{Path: path, Source: sourceOf(path, home)}
		msgs, err := session.Load(info)
		if err != nil {
			return err
		}
		fmt.Print(plainText(msgs, info.Source, display{tools: toolsShort}, 100))
		return nil
	}
	return fmt.Errorf("unknown command %q", args[0])
}

// sourceOf guesses the agent from where the file lives.
func sourceOf(path, home string) session.Source {
	for _, root := range session.DefaultRoots(home) {
		if strings.HasPrefix(path, root.Dir+string(filepath.Separator)) {
			return root.Source
		}
	}
	return session.Claude
}
