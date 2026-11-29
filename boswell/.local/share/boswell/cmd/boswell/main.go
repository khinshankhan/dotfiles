// Command boswell browses and searches old Claude Code, Codex and pi
// sessions.
//
//	boswell                   open the interactive browser
//	boswell ls [-n N] [-a AGENT]   list sessions, newest first
//	boswell search <words>    list sessions whose text contains every word
//	boswell cat <id|path>     print one session as plain text
package main

import (
	"flag"
	"fmt"
	"github.com/charmbracelet/x/ansi"
	"os"
	"path/filepath"
	"strings"

	tea "charm.land/bubbletea/v2"
	"github.com/khinshankhan/boswell/session"
)

const usage = `boswell browses and searches old Claude Code, Codex and pi sessions.

usage:
  boswell                          open the interactive browser
  boswell ls [-n N] [-a AGENT]     list sessions, newest first
  boswell search [-n N] [-a AGENT] <words>
                                   list sessions containing every word
  boswell cat <id|path>            print one session as plain text; id may be
                                   a unique prefix
  boswell help                     show this help

AGENT is claude, codex or pi.
`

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
		return runTUI(home)
	}
	switch args[0] {
	case "ls":
		return runList(home, args[1:], false)
	case "search":
		return runList(home, args[1:], true)
	case "cat":
		if len(args) != 2 {
			return fmt.Errorf("usage: boswell cat <id|path>")
		}
		return runCat(home, args[1])
	case "help", "-h", "--help":
		fmt.Print(usage)
		return nil
	}
	return fmt.Errorf("unknown command %q (try `boswell help`)", args[0])
}

func runTUI(home string) error {
	final, err := tea.NewProgram(newModel(home)).Run()
	if err != nil {
		return err
	}
	if fm, ok := final.(model); ok {
		if fm.pointer == "pointer" {
			fmt.Print(ansi.SetPointerShape("default"))
		}
		if fm.resume != "" {
			fmt.Println(fm.resume)
		}
	}
	return nil
}

// runList prints sessions as text for scripts and pipes. With search set,
// the remaining words are a content query.
func runList(home string, args []string, search bool) error {
	name := "ls"
	if search {
		name = "search"
	}
	fs := flag.NewFlagSet(name, flag.ContinueOnError)
	limit := fs.Int("n", 0, "show at most this many sessions (0 for all)")
	agent := fs.String("a", "", "only this agent: claude, codex or pi")
	fs.Usage = func() { fmt.Fprint(os.Stderr, usage) }
	if err := fs.Parse(args); err != nil {
		return err
	}
	query := strings.Join(fs.Args(), " ")
	if search && strings.TrimSpace(query) == "" {
		return fmt.Errorf("usage: boswell search <words>")
	}
	if !search && query != "" {
		return fmt.Errorf("ls takes no words; did you mean `boswell search %s`?", query)
	}

	roots := session.DefaultRoots(home)
	if *agent != "" {
		var kept []session.Root
		for _, r := range roots {
			if string(r.Source) == *agent {
				kept = append(kept, r)
			}
		}
		if len(kept) == 0 {
			return fmt.Errorf("unknown agent %q: want claude, codex or pi", *agent)
		}
		roots = kept
	}
	infos, err := session.Discover(roots)
	if err != nil {
		return err
	}

	type entry struct {
		info    session.Info
		snippet string
	}
	var entries []entry
	if search {
		for _, h := range session.Search(infos, query) {
			entries = append(entries, entry{h.Info, h.Snippet})
		}
	} else {
		for _, in := range infos {
			entries = append(entries, entry{info: in})
		}
	}
	if *limit > 0 && len(entries) > *limit {
		entries = entries[:*limit]
	}
	for _, e := range entries {
		in := e.info
		fmt.Printf("%s  %-6s  %-40s  %s\n", in.Modified.Local().Format("2006-01-02 15:04"), in.Source, strings.Replace(in.CWD, home, "~", 1), in.Title)
		if e.snippet != "" {
			fmt.Printf("    %s\n", e.snippet)
		}
		if search {
			fmt.Printf("    %s\n", in.Path)
		}
	}
	return nil
}

func runCat(home, ref string) error {
	// A path to a log needs no search of the session directories; an id does.
	var infos []session.Info
	if _, err := os.Stat(ref); err != nil {
		var err error
		if infos, err = session.Discover(session.DefaultRoots(home)); err != nil {
			return err
		}
	}
	info, err := resolveSession(infos, ref, home)
	if err != nil {
		return err
	}
	msgs, err := session.Load(info)
	if err != nil {
		return err
	}
	fmt.Print(plainText(msgs, info.Source, display{tools: toolsCompact}, 100))
	return nil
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
