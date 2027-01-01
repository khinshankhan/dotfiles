package session

import "strings"

// ResumeCommand is the shell command that reopens a session in its own
// agent, from the directory it was started in. It is empty for a source
// with no resume command.
func (i Info) ResumeCommand() string {
	var cmd string
	switch i.Source {
	case Claude:
		cmd = "claude --resume " + shellQuote(i.ID())
	case Codex:
		cmd = "codex resume " + shellQuote(i.ID())
	case Pi:
		cmd = "pi --session " + shellQuote(i.Path)
	case Agy:
		cmd = "agy --conversation " + shellQuote(i.ID())
	default:
		return ""
	}
	if i.CWD != "" {
		return "cd " + shellQuote(i.CWD) + " && " + cmd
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
