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
	toolsGrouped toolMode = iota // each run of calls folded into one summary line
	toolsCompact                 // one line per call, output only when it failed
	toolsShort                   // the call on one line, the first lines of output
	toolsFull                    // everything
	toolsHidden                  // conversation only
)

const toolModes = 5

func (t toolMode) String() string {
	return [...]string{"grouped", "compact", "short", "full", "hidden"}[t]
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
	// expanded holds the groups opened by hand, by the index of their first
	// message. terms are the search words: a group that contains one opens
	// itself so the match can be seen.
	expanded map[int]bool
	// calls holds single calls opened by hand, by message index.
	calls map[int]bool
	terms []string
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
	lineGroup
	lineGroupErr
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
	// fold says what opening this line does: nothing, open the folded run
	// of calls it heads, or open the one call it shows.
	fold foldKind
	// arg picks one of several things a line can open: which image.
	arg int
}

type foldKind int

const (
	foldNone foldKind = iota
	foldGroup
	foldCall
	foldImage // opens one attached image in the system viewer
)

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
	callOf := map[string]int{}
	for i, m := range msgs {
		if m.Kind == session.KindToolCall && m.CallID != "" {
			callOf[m.CallID] = i
		}
	}
	// callOpen is whether a call shows its full input and output: opened by
	// hand, or because it holds a search match.
	callOpen := func(i int) bool {
		if d.tools == toolsHidden || d.tools == toolsFull {
			return false
		}
		if d.calls[i] {
			return true
		}
		if len(d.terms) == 0 {
			return false
		}
		m := msgs[i]
		text := m.Name + " " + m.Summary + " " + m.Text
		if ri, ok := result[m.CallID]; ok {
			text += " " + msgs[ri].Text
		}
		text = strings.ToLower(text)
		for _, t := range d.terms {
			if strings.Contains(text, t) {
				return true
			}
		}
		return false
	}
	foldable := func(k foldKind) {
		out[len(out)-1].fold = k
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
	ordered := order(msgs)
	var groups map[int]*group
	if d.tools == toolsGrouped {
		groups = groupRuns(msgs, ordered, d)
	}
	mode := d.tools
	if mode == toolsGrouped {
		mode = toolsCompact
	}
	for _, i := range ordered {
		m := msgs[i]
		if !d.visible(m) {
			continue
		}
		if g := groups[i]; g != nil {
			open := d.expanded[g.first] || g.matches(msgs, d.terms)
			if i == g.first {
				if speaker != agent {
					add("", lineBlank, -1)
					add(string(src)+stampOf(m), lineHeaderAgent, i)
				}
				speaker = agent
				add("", lineBlank, -1)
				marker, kind := "> ", lineGroup
				if open {
					marker = "v "
				}
				if g.failed > 0 {
					kind = lineGroupErr
				}
				add(ansi.Truncate("  "+marker+g.summary(msgs), width, "..."), kind, i)
				foldable(foldGroup)
			}
			if !open {
				prevKind = m.Kind
				continue
			}
		}
		stamp := stampOf(m)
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
					for _, l := range wrapProse(strings.Join(b.lines, "\n"), width-4) {
						add("  "+l, lineUserText, i)
					}
					continue
				}
				add(fmt.Sprintf("  [pasted text, %s]", plural(len(b.lines), "line")), linePasteHead, i)
				shown := b.lines
				if d.tools != toolsFull && len(shown) > shortPasteLines {
					shown = shown[:shortPasteLines]
				}
				for _, l := range wrapProse(strings.Join(shown, "\n"), width-4) {
					add("  "+l, linePasted, i)
				}
				if len(shown) < len(b.lines) {
					add(fmt.Sprintf("  ... %d more lines (t to expand)", len(b.lines)-len(shown)), lineFold, i)
				}
			}
			for n, img := range m.Images {
				add("  "+imageLabel(n+1, img), lineImage, i)
				if len(img.Data) > 0 {
					foldable(foldImage)
					out[len(out)-1].arg = n
				}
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
			cm, canFold := mode, d.tools != toolsFull && d.tools != toolsHidden
			if callOpen(i) {
				cm = toolsFull
			}
			if (prevKind != session.KindToolCall || cm == toolsFull) && groups[i] == nil {
				add("", lineBlank, -1)
			}
			switch cm {
			case toolsFull:
				add("  $ "+m.Name, lineToolCall, i)
				if canFold {
					foldable(foldCall)
				}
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
				foldable(foldCall)
			default:
				add(ansi.Truncate(sanitize("  $ "+m.Name+"  "+m.Summary), width, "..."), lineToolCall, i)
				foldable(foldCall)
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
			rm := mode
			if ci, ok := callOf[m.CallID]; ok && callOpen(ci) {
				rm = toolsFull
			}
			switch {
			case rm == toolsCompact && !m.IsError:
				// The call line already says how much output there was.
				continue
			case rm == toolsCompact && len(ls) > errorOutputLines:
				shown = ls[:errorOutputLines]
			case rm == toolsShort && len(ls) > shortOutputLines:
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

func stampOf(m session.Message) string {
	if m.Time.IsZero() {
		return ""
	}
	return "  " + m.Time.Local().Format("Jan _2 15:04")
}

// group is a run of consecutive tool calls and their output, shown as one
// line until opened.
type group struct {
	first   int // index of the first message, which names the group
	members []int
	failed  int
}

// groupRuns finds the runs of visible tool messages, keyed by every member.
func groupRuns(msgs []session.Message, ordered []int, d display) map[int]*group {
	groups := map[int]*group{}
	var cur *group
	for _, i := range ordered {
		m := msgs[i]
		if !d.visible(m) {
			continue
		}
		if m.Kind != session.KindToolCall && m.Kind != session.KindToolResult {
			cur = nil
			continue
		}
		if cur == nil {
			cur = &group{first: i}
		}
		cur.members = append(cur.members, i)
		if m.IsError {
			cur.failed++
		}
		groups[i] = cur
	}
	return groups
}

// matches reports whether any search term appears in the group.
func (g *group) matches(msgs []session.Message, terms []string) bool {
	for _, i := range g.members {
		m := msgs[i]
		text := strings.ToLower(m.Name + " " + m.Summary + " " + m.Text)
		for _, t := range terms {
			if strings.Contains(text, t) {
				return true
			}
		}
	}
	return false
}

// toolKind sorts tools from all three agents into the few things worth
// saying in a summary: ran shell commands, read files, edited files.
func toolKind(name string) string {
	switch strings.ToLower(name) {
	case "bash", "exec_command", "shell", "local_shell", "write_stdin", "run_shell_command":
		return "shell"
	case "read", "view", "read_file":
		return "read"
	case "edit", "write", "multiedit", "notebookedit", "apply_patch", "str_replace_editor":
		return "edit"
	case "grep", "glob", "find", "ls", "toolsearch":
		return "search"
	case "webfetch", "websearch", "web_search":
		return "web"
	case "task", "agent":
		return "agent"
	}
	return "other:" + name
}

// summary reads like "ran 3 shell commands, read 2 files, 1 failed".
func (g *group) summary(msgs []session.Message) string {
	var order []string
	counts := map[string]int{}
	for _, i := range g.members {
		if msgs[i].Kind != session.KindToolCall {
			continue
		}
		k := toolKind(msgs[i].Name)
		if counts[k] == 0 {
			order = append(order, k)
		}
		counts[k]++
	}
	var parts []string
	for _, k := range order {
		n := counts[k]
		switch {
		case k == "shell":
			parts = append(parts, "ran "+pluralN(n, "shell command"))
		case k == "read":
			parts = append(parts, "read "+pluralN(n, "file"))
		case k == "edit":
			parts = append(parts, "edited "+pluralN(n, "file"))
		case k == "search":
			parts = append(parts, "searched for "+pluralN(n, "pattern"))
		case k == "web":
			parts = append(parts, "made "+pluralN(n, "web request"))
		case k == "agent":
			parts = append(parts, "ran "+pluralN(n, "agent"))
		default:
			parts = append(parts, "used "+strings.TrimPrefix(k, "other:")+" "+pluralN(n, "time"))
		}
	}
	if len(parts) == 0 {
		parts = append(parts, "tool output")
	}
	out := strings.Join(parts, ", ")
	if g.failed > 0 {
		out += fmt.Sprintf(", %d failed", g.failed)
	}
	return out
}

func pluralN(n int, noun string) string {
	if n == 1 {
		return "1 " + noun
	}
	return fmt.Sprintf("%d %ss", n, noun)
}

func plural(n int, noun string) string {
	if n == 1 {
		return "1 " + noun
	}
	return fmt.Sprintf("%d %ss", n, noun)
}

// imageLabel is the placeholder line shown where an image was attached.
func imageLabel(n int, img session.Image) string {
	kind := strings.TrimPrefix(img.MediaType, "image/")
	if kind == "" {
		kind = "image"
	}
	if len(img.Data) == 0 {
		return fmt.Sprintf("[image %d: %s, not stored in the log]", n, kind)
	}
	return fmt.Sprintf("[image %d: %s, %d KB]  (click or e to open)", n, kind, (len(img.Data)+1023)/1024)
}
