package main

import (
	"fmt"
	"regexp"
	"strings"
	"time"

	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

// toolMode is how much of each tool call the transcript shows.
type toolMode int

const (
	toolsCompact toolMode = iota // one line per call, output only when it failed
	toolsShort                   // the call on one line, the first lines of output
	toolsFull                    // everything
	toolsHidden                  // conversation only
)

const toolModes = 4

func (t toolMode) String() string {
	return [...]string{"compact", "short", "full", "hidden"}[t]
}

const (
	shortOutputLines = 6
	errorOutputLines = 4
	shortPasteLines  = 10
)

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
	linePasted
	linePasteHead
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
	// result is each call's output, so a compact call line can say how much
	// output it produced.
	result := map[string]int{}
	for i, m := range msgs {
		if m.Kind == session.KindToolResult && m.CallID != "" {
			if _, seen := result[m.CallID]; !seen {
				result[m.CallID] = i
			}
		}
	}
	// speaker is who the last thing shown belongs to. The agent's text,
	// thinking and tool calls all count as the agent, so its name appears
	// once per turn rather than after every tool call.
	const (
		nobody = iota
		person
		agent
		other
	)
	speaker, prevKind, turn := nobody, session.Kind(-1), 0
	var last time.Time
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
			turn++
			add("", lineBlank, -1)
			add(strings.Repeat("-", width), lineRule, -1)
			add("", lineBlank, -1)
			gap := ""
			if !last.IsZero() && !m.Time.IsZero() && m.Time.Sub(last) >= time.Minute {
				gap = "  (+" + formatSpan(m.Time.Sub(last)) + ")"
			}
			add(fmt.Sprintf("you  #%d%s%s", turn, stamp, gap), lineHeaderUser, i)
			speaker = person
			for _, b := range userBlocks(m.Text) {
				if !b.pasted {
					for _, l := range wrapProse(strings.Join(b.lines, "\n"), width-2) {
						add("| "+l, lineUserText, i)
					}
					continue
				}
				add(fmt.Sprintf("| [pasted text, %s]", plural(len(b.lines), "line")), linePasteHead, i)
				shown := b.lines
				if d.tools != toolsFull && len(shown) > shortPasteLines {
					shown = shown[:shortPasteLines]
				}
				for _, l := range wrapProse(strings.Join(shown, "\n"), width-2) {
					add("| "+l, linePasted, i)
				}
				if len(shown) < len(b.lines) {
					add(fmt.Sprintf("| ... %d more lines (t to expand)", len(b.lines)-len(shown)), lineFold, i)
				}
			}
			for n, img := range m.Images {
				add("| "+imageLabel(n+1, img), lineImage, i)
			}
		case session.KindAssistant:
			if speaker != agent {
				add("", lineBlank, -1)
				add(string(src)+stamp, lineHeaderAgent, i)
			} else {
				add("", lineBlank, i)
			}
			speaker = agent
			for _, l := range markdown(m.Text, width-2) {
				shifted := make([]span, len(l.spans))
				for k, sp := range l.spans {
					shifted[k] = span{sp.start + 2, sp.end + 2, sp.attr}
				}
				out = append(out, line{text: "  " + l.text, kind: l.kind, msg: i, spans: shifted})
			}
		case session.KindThinking:
			if speaker != agent {
				add("", lineBlank, -1)
				add(string(src)+stamp, lineHeaderAgent, i)
			}
			speaker = agent
			add("", lineBlank, -1)
			add("  thinking", lineHeaderOther, i)
			for _, l := range wrap(m.Text, width-4) {
				add("    "+l, lineThinking, i)
			}
		case session.KindMeta:
			speaker = other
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
			if speaker != agent {
				add("", lineBlank, -1)
				add(string(src)+stamp, lineHeaderAgent, i)
			}
			speaker = agent
			// Space a call off from what came before. Compact calls sit
			// together as a list.
			if prevKind != session.KindToolCall || d.tools == toolsFull {
				add("", lineBlank, -1)
			}
			switch d.tools {
			case toolsFull:
				add("  $ "+m.Name, lineToolCall, i)
				for _, l := range wrap(m.Text, width-6) {
					add("      "+l, lineToolCall, i)
				}
			case toolsCompact:
				text, kind := "  $ "+m.Name+"  "+m.Summary, lineToolCall
				note := ""
				if ri, ok := result[m.CallID]; ok {
					if msgs[ri].IsError {
						note, kind = "failed", lineToolErr
					} else if n := countLines(msgs[ri].Text); n > 0 {
						note = plural(n, "line")
					}
				}
				add(compactCall(sanitize(text), note, width), kind, i)
			default:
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
			switch {
			case d.tools == toolsCompact && !m.IsError:
				// The call line already says how much output there was.
				continue
			case d.tools == toolsCompact && len(ls) > errorOutputLines:
				shown = ls[:errorOutputLines]
			case d.tools == toolsShort && len(ls) > shortOutputLines:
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
		if !m.Time.IsZero() {
			last = m.Time
		}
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

// textBlock is a run of lines from a prompt, either typed or pasted.
type textBlock struct {
	pasted bool
	lines  []string
}

var (
	pasteOpenRE  = regexp.MustCompile(`^\s*<pasted_content\b[^>]*>\s*$`)
	pasteCloseRE = regexp.MustCompile(`^\s*</pasted_content\b[^>]*>\s*$`)
)

// userBlocks splits a prompt into typed and pasted runs. The harness wraps a
// paste in <pasted_content> tags the person never typed, so the tags are
// dropped and the paste is marked as one. Blank lines at the edges of each
// run are trimmed.
func userBlocks(text string) []textBlock {
	var out []textBlock
	var cur []string
	pasted := false
	flush := func() {
		for len(cur) > 0 && strings.TrimSpace(cur[0]) == "" {
			cur = cur[1:]
		}
		for len(cur) > 0 && strings.TrimSpace(cur[len(cur)-1]) == "" {
			cur = cur[:len(cur)-1]
		}
		if len(cur) > 0 {
			out = append(out, textBlock{pasted: pasted, lines: cur})
		}
		cur = nil
	}
	for _, l := range strings.Split(text, "\n") {
		switch {
		case !pasted && pasteOpenRE.MatchString(l):
			flush()
			pasted = true
		case pasted && pasteCloseRE.MatchString(l):
			flush()
			pasted = false
		default:
			cur = append(cur, l)
		}
	}
	flush()
	return out
}

// compactCall is a tool call on one row with a note about its output pushed
// to the right edge.
func compactCall(text, note string, width int) string {
	if note == "" {
		return ansi.Truncate(text, width, "...")
	}
	room := width - len(note) - 2
	text = ansi.Truncate(text, room, "...")
	pad := max(2, width-ansi.StringWidth(text)-len(note))
	return text + strings.Repeat(" ", pad) + note
}

func countLines(s string) int {
	s = strings.TrimRight(s, "\n")
	if s == "" {
		return 0
	}
	return strings.Count(s, "\n") + 1
}

// formatSpan is a duration in the one or two units that matter: 4m, 2h 10m.
func formatSpan(d time.Duration) string {
	switch {
	case d < time.Hour:
		return fmt.Sprintf("%dm", int(d.Minutes()))
	case d < 24*time.Hour:
		h, m := int(d.Hours()), int(d.Minutes())%60
		if m == 0 {
			return fmt.Sprintf("%dh", h)
		}
		return fmt.Sprintf("%dh %dm", h, m)
	}
	return fmt.Sprintf("%dd", int(d.Hours()/24))
}
