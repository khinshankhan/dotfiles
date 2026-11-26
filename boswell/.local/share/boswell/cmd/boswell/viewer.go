package main

import (
	"fmt"
	"strings"
	"unicode/utf8"

	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
	"github.com/khinshankhan/boswell/session"
)

// viewerModel shows one session as a scrollable transcript.
type viewerModel struct {
	info  session.Info
	msgs  []session.Message
	disp  display
	lines []line
	top   int
	width int

	// search state: terms highlight, matches are the lines that contain one.
	terms     []string
	matches   []int
	current   int
	searching bool
	input     string
	savedTop  int
}

func newViewer(info session.Info, msgs []session.Message, width int) viewerModel {
	v := viewerModel{info: info, msgs: msgs, width: width, disp: display{tools: toolsShort}}
	v.rebuild(-1)
	return v
}

// rebuild lays the transcript out again. anchor is the message to keep in
// view (a toggle or resize changes line counts); -1 keeps the top line.
func (v *viewerModel) rebuild(anchor int) {
	v.lines = buildLines(v.msgs, v.info.Source, v.disp, max(20, v.width))
	if anchor >= 0 {
		v.top = v.lineOfMessage(anchor)
	}
	v.findMatches()
}

// findMatches lists the lines that contain any search term, and points
// current at the first one at or after the top of the screen.
func (v *viewerModel) findMatches() {
	v.matches = v.matches[:0]
	if len(v.terms) == 0 {
		return
	}
	for n, l := range v.lines {
		if l.kind == lineBlank {
			continue
		}
		lower := strings.ToLower(l.text)
		for _, t := range v.terms {
			if strings.Contains(lower, t) {
				v.matches = append(v.matches, n)
				break
			}
		}
	}
	v.current = 0
	for i, n := range v.matches {
		if n >= v.top {
			v.current = i
			break
		}
	}
}

// setQuery starts highlighting query and, when jump is set, scrolls to the
// first match at or after the top of the screen.
func (v *viewerModel) setQuery(query string, jump bool, height int) {
	v.terms = session.Terms(query)
	v.findMatches()
	if jump {
		v.showMatch(height)
	}
}

// showMatch scrolls so the current match sits a third of the way down.
func (v *viewerModel) showMatch(height int) {
	if len(v.matches) == 0 {
		return
	}
	v.top = v.matches[v.current] - height/3
	v.clamp(height)
}

func (v *viewerModel) stepMatch(dir, height int) {
	if len(v.matches) == 0 {
		return
	}
	v.current = (v.current + dir + len(v.matches)) % len(v.matches)
	v.showMatch(height)
}

func (v viewerModel) searchStatus() string {
	switch {
	case v.searching:
		return styleAccent.Render("/ ") + v.input + styleAccent.Render("_") + v.matchCount()
	case len(v.terms) > 0:
		return styleDim.Render("/ "+strings.Join(v.terms, " ")) + v.matchCount() + styleDim.Render("  n/N next/prev  esc clears")
	}
	return ""
}

func (v viewerModel) matchCount() string {
	if len(v.matches) == 0 {
		return styleError.Render("  no matches")
	}
	return styleDim.Render(fmt.Sprintf("  %d/%d", v.current+1, len(v.matches)))
}

// lineOfMessage is the first line of message i, or of the next visible
// message after it.
func (v viewerModel) lineOfMessage(i int) int {
	for n, l := range v.lines {
		if l.msg >= i {
			return n
		}
	}
	return max(0, len(v.lines)-1)
}

// messageAtTop is the message under the top row of the screen.
func (v viewerModel) messageAtTop() int {
	for n := v.top; n < len(v.lines); n++ {
		if v.lines[n].msg >= 0 {
			return v.lines[n].msg
		}
	}
	return -1
}

func (v *viewerModel) clamp(height int) {
	v.top = max(0, min(v.top, len(v.lines)-height))
}

func (v *viewerModel) scroll(delta, height int) {
	v.top += delta
	v.clamp(height)
}

// jumpUser moves to the next (dir 1) or previous (dir -1) message the
// person typed, the quickest way through a long session.
func (v *viewerModel) jumpUser(dir, height int) {
	cur := v.messageAtTop()
	for n := v.top + dir; n >= 0 && n < len(v.lines); n += dir {
		l := v.lines[n]
		if l.kind == lineHeaderUser && l.msg != cur {
			v.top = n
			v.clamp(height)
			return
		}
	}
}

// update handles a key. It returns a status message for the footer and
// whether the viewer should close.
func (v *viewerModel) update(msg tea.KeyPressMsg, height int) (status string, cmd tea.Cmd, back bool) {
	if v.searching {
		v.updateSearchInput(msg, height)
		return "", nil, false
	}
	switch msg.String() {
	case "q", "backspace", "left", "h":
		return "", nil, true
	case "esc":
		if len(v.terms) > 0 {
			v.setQuery("", false, height)
			return "", nil, false
		}
		return "", nil, true
	case "/":
		v.searching = true
		v.input = ""
		v.savedTop = v.top
	case "n":
		v.stepMatch(1, height)
	case "N":
		v.stepMatch(-1, height)
	case "y":
		i := v.messageAtTop()
		if i < 0 {
			return "", nil, false
		}
		text := messageText(v.msgs[i])
		return fmt.Sprintf("copied message (%d chars)", len(text)), copyToClipboard(text), false
	case "Y":
		text := plainText(v.msgs, v.info.Source, v.disp, 100)
		return fmt.Sprintf("copied transcript (%d chars)", len(text)), copyToClipboard(text), false
	case "down", "j", "enter":
		v.scroll(1, height)
	case "up", "k":
		v.scroll(-1, height)
	case "pgdown", "space", "ctrl+f":
		v.scroll(height-1, height)
	case "pgup", "b", "ctrl+b":
		v.scroll(-(height - 1), height)
	case "ctrl+d", "d":
		v.scroll(height/2, height)
	case "ctrl+u", "u":
		v.scroll(-height/2, height)
	case "home", "g":
		v.top = 0
	case "end", "G":
		v.top = len(v.lines)
		v.clamp(height)
	case "]":
		v.jumpUser(1, height)
	case "[":
		v.jumpUser(-1, height)
	case "t":
		anchor := v.messageAtTop()
		v.disp.tools = (v.disp.tools + 1) % 3
		v.rebuild(anchor)
		v.clamp(height)
		return "tools: " + v.disp.tools.String(), nil, false
	case "T":
		anchor := v.messageAtTop()
		v.disp.thinking = !v.disp.thinking
		v.rebuild(anchor)
		v.clamp(height)
		return "thinking: " + onOff(v.disp.thinking), nil, false
	case "m":
		anchor := v.messageAtTop()
		v.disp.meta = !v.disp.meta
		v.rebuild(anchor)
		v.clamp(height)
		return "context: " + onOff(v.disp.meta), nil, false
	}
	return "", nil, false
}

// updateSearchInput edits the search as you type, jumping to the first
// match each keystroke. Esc puts the screen back where it was.
func (v *viewerModel) updateSearchInput(msg tea.KeyPressMsg, height int) {
	switch msg.String() {
	case "enter":
		v.searching = false
	case "esc":
		v.searching = false
		v.top = v.savedTop
		v.setQuery("", false, height)
	case "backspace":
		if r := []rune(v.input); len(r) > 0 {
			v.input = string(r[:len(r)-1])
			v.top = v.savedTop
			v.setQuery(v.input, true, height)
		}
	case "ctrl+u":
		v.input = ""
		v.top = v.savedTop
		v.setQuery("", false, height)
	default:
		if t := msg.Key().Text; t != "" {
			v.input += t
			v.top = v.savedTop
			v.setQuery(v.input, true, height)
		}
	}
}

func onOff(b bool) string {
	if b {
		return "shown"
	}
	return "hidden"
}

// viewLines draws height rows starting at the top line.
func (v viewerModel) viewLines(height int) []string {
	var out []string
	for n := v.top; n < len(v.lines) && len(out) < height; n++ {
		out = append(out, v.styleLine(n))
	}
	return out
}

func (v viewerModel) styleLine(n int) string {
	l := v.lines[n]
	base := v.baseStyle(l)
	if len(v.terms) == 0 || l.kind == lineBlank {
		if l.kind == lineUserText {
			return styleUser.Render("|") + base.Render(strings.TrimPrefix(l.text, "|"))
		}
		return base.Render(l.text)
	}
	hi := styleMatch
	if len(v.matches) > 0 && v.matches[v.current] == n {
		hi = styleMatchCur
	}
	return highlight(l.text, v.terms, base, hi)
}

func (v viewerModel) baseStyle(l line) lipgloss.Style {
	switch l.kind {
	case lineHeaderUser:
		return styleUser
	case lineHeaderAgent:
		return sourceStyle(v.info.Source).Bold(true)
	case lineHeaderOther:
		return styleDim.Bold(true)
	case lineThinking:
		return styleThinking
	case lineToolCall:
		return styleTool
	case lineToolOut:
		return styleToolOut
	case lineToolErr:
		return styleError
	case lineMeta:
		return styleMeta
	case lineFold:
		return styleFold
	case lineRule:
		return styleRule
	}
	return lipgloss.NewStyle()
}

func (v viewerModel) header() string {
	return styleTitle.Render(v.info.Title)
}

// details is the line under the title: who, where, when, how long, and how
// far down you are.
func (v viewerModel) details(height int) string {
	prompts := 0
	for _, m := range v.msgs {
		if m.Kind == session.KindUser {
			prompts++
		}
	}
	started := v.info.Started
	if len(v.msgs) > 0 && !v.msgs[0].Time.IsZero() {
		started = v.msgs[0].Time
	}
	parts := []string{
		sourceStyle(v.info.Source).Bold(true).Render(string(v.info.Source)),
		styleDim.Render(homeShort(v.info.CWD)),
		styleDim.Render(started.Local().Format("Jan _2 2006 15:04")),
		styleDim.Render(fmt.Sprintf("%s, %s", plural(prompts, "prompt"), plural(len(v.msgs), "message"))),
		styleDim.Render(v.position(height)),
	}
	return strings.Join(parts, styleDim.Render("  "))
}

func (v viewerModel) position(height int) string {
	if len(v.lines) <= height {
		return "all"
	}
	return fmt.Sprintf("%d%%", min(100, (v.top+height)*100/len(v.lines)))
}

// highlight styles text with base, and every case-insensitive occurrence of
// a term with hi.
func highlight(text string, terms []string, base, hi lipgloss.Style) string {
	lower := strings.ToLower(text)
	if len(lower) != len(text) {
		return base.Render(text)
	}
	marked := make([]bool, len(text))
	for _, t := range terms {
		for from := 0; ; {
			i := strings.Index(lower[from:], t)
			if i < 0 {
				break
			}
			for k := from + i; k < from+i+len(t); k++ {
				marked[k] = true
			}
			from += i + len(t)
		}
	}
	var b strings.Builder
	for start := 0; start < len(text); {
		end := start
		for end < len(text) && marked[end] == marked[start] {
			end++
		}
		// Never split inside a multi-byte rune.
		for end < len(text) && !utf8.RuneStart(text[end]) {
			end++
		}
		style := base
		if marked[start] {
			style = hi
		}
		b.WriteString(style.Render(text[start:end]))
		start = end
	}
	return b.String()
}

func plural(n int, noun string) string {
	if n == 1 {
		return "1 " + noun
	}
	return fmt.Sprintf("%d %ss", n, noun)
}
