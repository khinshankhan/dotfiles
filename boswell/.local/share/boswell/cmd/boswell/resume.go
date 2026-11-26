package main

import (
	"path/filepath"
	"strings"

	"github.com/khinshankhan/boswell/session"
)

// resumeCommand is the shell command that reopens a session in its own
// agent, from the directory it was started in.
func resumeCommand(info session.Info) string {
	base := strings.TrimSuffix(filepath.Base(info.Path), ".jsonl")
	var cmd string
	switch info.Source {
	case session.Claude:
		cmd = "claude --resume " + shellQuote(base)
	case session.Codex:
		// rollout-<timestamp>-<uuid>: the id is the trailing UUID.
		id := base
		if len(id) > 36 {
			id = id[len(id)-36:]
		}
		cmd = "codex resume " + shellQuote(id)
	case session.Pi:
		cmd = "pi --session " + shellQuote(info.Path)
	default:
		return ""
	}
	if info.CWD != "" {
		return "cd " + shellQuote(info.CWD) + " && " + cmd
	}
	return cmd
}

// shellQuote leaves plain words alone and single-quotes everything else.
func shellQuote(s string) string {
	if s != "" && strings.IndexFunc(s, func(r rune) bool {
		return !(r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9' || strings.ContainsRune("/._-+=:@%~", r))
	}) < 0 {
		return s
	}
	return "'" + strings.ReplaceAll(s, "'", `'\''`) + "'"
}
