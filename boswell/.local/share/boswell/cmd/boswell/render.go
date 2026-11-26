package main

import (
	"fmt"
	"strings"

	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

// toolMode is how much of each tool call the transcript shows.
type toolMode int

const (
	toolsShort  toolMode = iota // the call on one line, the first lines of output
	toolsFull                   // everything
	toolsHidden                 // conversation only
)

func (t toolMode) String() string {
	return [...]string{"short", "full", "hidden"}[t]
}

const shortOutputLines = 6

type display struct {
	tools    toolMode
	thinking bool
	meta     bool
}

type lineKind int

const (
	lineText lineKind = iota
	lineHeaderUser
	lineHeaderAgent
	lineHeaderOther
	lineThinking
	lineToolCall
	lineToolOut
	lineToolErr
	lineMeta
	lineFold
	lineBlank
	lineRule
	lineUserText
	lineCode
	lineImage
)

// line is one screen row of the transcript, plain text plus how to style
// it. Keeping text unstyled until draw time makes search and copy simple.
type line struct {
	text  string
	kind  lineKind
	msg   int // index into the message slice; -1 for spacing
	spans []span
}

// visible reports whether a message shows under the current toggles.
func (d display) visible(m session.Message) bool {
	switch m.Kind {
	case session.KindThinking:
		return d.thinking
	case session.KindMeta:
		return d.meta
	case session.KindToolCall, session.KindToolResult:
		return d.tools != toolsHidden
	}
	return true
}

// sanitize makes tool output safe to draw: no escape sequences, no carriage
// returns, tabs expanded, other control bytes dropped.
func sanitize(s string) string {
	s = ansi.Strip(s)
	s = strings.ReplaceAll(s, "\r\n", "\n")
	s = strings.ReplaceAll(s, "\t", "    ")
	return strings.Map(func(r rune) rune {
		if r == '\n' || r >= 0x20 && r != 0x7f {
			return r
		}
		return -1
	}, s)
}

func wrap(s string, width int) []string {
	s = sanitize(strings.TrimRight(s, "\n"))
	if width < 10 {
		width = 10
	}
	return strings.Split(ansi.Wrap(s, width, ""), "\n")
}

// maxTextWidth keeps lines readable on a very wide window.
const maxTextWidth = 110

// order lists message indices for display. A tool result goes directly
// under its call, even when the agent wrote every call before every
// result; results with no matching call stay where they were.
func order(msgs []session.Message) []int {
	calls := map[string]bool{}
	results := map[string][]int{}
	for i, m := range msgs {
		switch {
		case m.Kind == session.KindToolCall && m.CallID != "":
			calls[m.CallID] = true
		case m.Kind == session.KindToolResult && m.CallID != "":
			results[m.CallID] = append(results[m.CallID], i)
		}
	}
	out := make([]int, 0, len(msgs))
	for i, m := range msgs {
		switch {
		case m.Kind == session.KindToolCall && m.CallID != "":
			out = append(out, i)
			out = append(out, results[m.CallID]...)
		case m.Kind == session.KindToolResult && calls[m.CallID]:
			// already placed under its call
		default:
			out = append(out, i)
		}
	}
	return out
}

// buildLines lays out the transcript for a width. Turns are separated by a
// rule and each message gets a header naming who spoke, except tool output,
// which sits under its call.
func buildLines(msgs []session.Message, src session.Source, d display, width int) []line {
	width = min(width, maxTextWidth)
	var out []line
	add := func(text string, kind lineKind, msg int) {
		out = append(out, line{text: text, kind: kind, msg: msg})
	}
	prevKind := session.Kind(-1)
	for _, i := range order(msgs) {
		m := msgs[i]
		if !d.visible(m) {
			continue
		}
		stamp := ""
		if !m.Time.IsZero() {
			stamp = "  " + m.Time.Local().Format("Jan _2 15:04")
		}
		switch m.Kind {
		case session.KindUser:
			add("", lineBlank, -1)
			add(strings.Repeat("-", width), lineRule, -1)
			add("", lineBlank, -1)
			add("you"+stamp, lineHeaderUser, i)
			if strings.TrimSpace(m.Text) != "" {
				for _, l := range wrap(m.Text, width-2) {
					add("| "+l, lineUserText, i)
				}
			}
			for n, img := range m.Images {
				add("| "+imageLabel(n+1, img), lineImage, i)
			}
		case session.KindAssistant:
			if prevKind != session.KindAssistant {
				add("", lineBlank, -1)
				add(string(src)+stamp, lineHeaderAgent, i)
			} else {
				add("", lineBlank, i)
			}
			for _, l := range markdown(m.Text, width-2) {
				shifted := make([]span, len(l.spans))
				for k, sp := range l.spans {
					shifted[k] = span{sp.start + 2, sp.end + 2, sp.attr}
				}
				out = append(out, line{text: "  " + l.text, kind: l.kind, msg: i, spans: shifted})
			}
		case session.KindThinking:
			add("", lineBlank, -1)
			add("  thinking", lineHeaderOther, i)
			for _, l := range wrap(m.Text, width-4) {
				add("    "+l, lineThinking, i)
			}
		case session.KindMeta:
			add("", lineBlank, -1)
			name := "context"
			if m.Name != "" {
				name += " (" + m.Name + ")"
			}
			add("  "+name+stamp, lineHeaderOther, i)
			for _, l := range wrap(m.Text, width-4) {
				add("    "+l, lineMeta, i)
			}
		case session.KindToolCall:
			// Space a call off from the output of the one before it.
			if prevKind != session.KindToolCall || d.tools == toolsFull {
				add("", lineBlank, -1)
			}
			if d.tools == toolsFull {
				add("  $ "+m.Name, lineToolCall, i)
				for _, l := range wrap(m.Text, width-6) {
					add("      "+l, lineToolCall, i)
				}
			} else {
				add(ansi.Truncate(sanitize("  $ "+m.Name+"  "+m.Summary), width, "..."), lineToolCall, i)
			}
		case session.KindToolResult:
			kind := lineToolOut
			if m.IsError {
				kind = lineToolErr
			}
			ls := wrap(m.Text, width-6)
			if len(ls) == 1 && ls[0] == "" {
				ls = []string{"(no output)"}
			}
			shown := ls
			if d.tools == toolsShort && len(ls) > shortOutputLines {
				shown = ls[:shortOutputLines]
			}
			for _, l := range shown {
				add("    | "+l, kind, i)
			}
			if len(shown) < len(ls) {
				add(fmt.Sprintf("    | ... %d more lines (t to expand)", len(ls)-len(shown)), lineFold, i)
			}
		}
		prevKind = m.Kind
	}
	for len(out) > 0 && out[0].kind == lineBlank {
		out = out[1:]
	}
	return out
}

// plainText renders the whole transcript as text for copying, an editor or
// a pipe.
func plainText(msgs []session.Message, src session.Source, d display, width int) string {
	var b strings.Builder
	for _, l := range buildLines(msgs, src, d, width) {
		b.WriteString(l.text)
		b.WriteByte('\n')
	}
	return b.String()
}

// messageText is one message as it would be pasted: tool calls keep their
// full input, everything else is the raw text.
func messageText(m session.Message) string {
	if m.Kind == session.KindToolCall {
		return m.Text
	}
	return strings.TrimRight(m.Text, "\n")
}
