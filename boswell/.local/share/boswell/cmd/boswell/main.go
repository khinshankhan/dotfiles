// Command boswell browses and searches old Claude Code, Codex, pi and Antigravity
// sessions.
//
//	boswell                   open the interactive browser
//	boswell ls [-n N] [-a AGENT] [--json]   list sessions, newest first
//	boswell search <words>    list sessions whose text contains every word
//	boswell cat <id|path>     print one session as plain text or JSON
package main

import (
	"flag"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/render"
	"github.com/khinshankhan/boswell/session"
)

const usage = `boswell browses and searches old Claude Code, Codex, pi and Antigravity sessions.

usage:
  boswell                          open the interactive browser
  boswell ls [-n N] [-a AGENT] [--json]
                                   list sessions, newest first
  boswell search [-n N] [-a AGENT] [--json] <words>
                                   list sessions containing every word
  boswell cat [--json] <id|path>   print one session as plain text, or as
                                   JSON messages; id may be a unique prefix
  boswell help                     show this help

AGENT is claude, codex, pi or agy. --json prints one JSON document to stdout.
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
		return runCat(home, args[1:])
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
	asJSON := fs.Bool("json", false, "print JSON instead of text")
	limit := fs.Int("n", 0, "show at most this many sessions (0 for all)")
	agent := fs.String("a", "", "only this agent: claude, codex, pi or agy")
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
			return fmt.Errorf("unknown agent %q: want claude, codex, pi or agy", *agent)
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
		hit     *session.Hit
	}
	var entries []entry
	if search {
		for _, h := range session.Search(infos, query) {
			h := h
			entries = append(entries, entry{h.Info, h.Snippet, &h})
		}
	} else {
		for _, in := range infos {
			entries = append(entries, entry{info: in})
		}
	}
	if *limit > 0 && len(entries) > *limit {
		entries = entries[:*limit]
	}
	if *asJSON {
		live, now := session.LiveSessions(home), time.Now()
		out := make([]sessionJSON, 0, len(entries))
		for _, e := range entries {
			sj := toSessionJSON(e.info, live, now)
			if e.hit != nil {
				sj.Matches, sj.FirstMessage, sj.Snippet = &e.hit.Conversation, &e.hit.Message, e.hit.Snippet
			}
			out = append(out, sj)
		}
		return writeJSON(os.Stdout, out)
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

func runCat(home string, args []string) error {
	fs := flag.NewFlagSet("cat", flag.ContinueOnError)
	asJSON := fs.Bool("json", false, "print JSON instead of text")
	fs.Usage = func() { fmt.Fprint(os.Stderr, usage) }
	if err := fs.Parse(args); err != nil {
		return err
	}
	if fs.NArg() != 1 {
		return fmt.Errorf("usage: boswell cat [--json] <id|path>")
	}
	ref := fs.Arg(0)

	// A path to a log needs no search of the session directories; an id
	// does, and JSON wants the title and directory the index provides.
	var infos []session.Info
	if _, err := os.Stat(ref); err != nil || *asJSON {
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
	if *asJSON {
		return writeJSON(os.Stdout, struct {
			Session  sessionJSON   `json:"session"`
			Messages []messageJSON `json:"messages"`
		}{toSessionJSON(info, session.LiveSessions(home), time.Now()), toMessagesJSON(msgs)})
	}
	fmt.Print(render.PlainText(msgs, info.Source, render.Display{Tools: render.ToolsCompact}, 100))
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
