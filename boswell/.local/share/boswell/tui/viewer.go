package tui

import (
	"fmt"
	"strings"
	"unicode/utf8"

	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/render"
	"github.com/khinshankhan/boswell/session"
)

// viewerModel shows one session as a scrollable transcript.
type viewerModel struct {
	info  session.Info
	live  session.Activity
	msgs  []session.Message
	disp  render.Display
	lines []render.Line
	top   int
	width int

	// search state: terms highlight, matches are the lines that contain one.
	terms     []string
	matches   []int
	current   int
	searching bool
	input     string
	savedTop  int

	// focus is the folded run or call selected for opening, identified by
	// what it is so it survives the transcript being laid out again.
	focus focusRef

	// hoverRow is the body row under the mouse, or -1. Foldable lines light
	// up as the pointer crosses them.
	hoverRow, hoverCol int
}

// focusRef names a foldable line: its kind and message index. msg is -1
// when nothing is selected.
type focusRef struct {
	kind render.FoldKind
	msg  int
	arg  int
}

var noFocus = focusRef{msg: -1}

func newViewer(info session.Info, msgs []session.Message, width int) viewerModel {
	v := viewerModel{info: info, msgs: msgs, width: width, focus: noFocus, hoverRow: -1,
		disp: render.Display{Tools: render.ToolsGrouped, Expanded: map[int]bool{}, Calls: map[int]bool{}}}
	v.rebuild(-1)
	return v
}

// rebuild lays the transcript out again. anchor is the message to keep in
// view (a toggle or resize changes line counts); -1 keeps the top line.
func (v *viewerModel) rebuild(anchor int) {
	v.lines = render.BuildLines(v.msgs, v.info.Source, v.disp, max(20, v.width))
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
		if l.Kind == render.LineBlank {
			continue
		}
		lower := strings.ToLower(l.Text)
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
	v.disp.Terms = v.terms
	v.rebuild(v.messageAtTop())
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
		if l.Msg >= i {
			return n
		}
	}
	return max(0, len(v.lines)-1)
}

// messageAtTop is the message under the top row of the screen.
func (v viewerModel) messageAtTop() int {
	for n := v.top; n < len(v.lines); n++ {
		if v.lines[n].Msg >= 0 {
			return v.lines[n].Msg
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
		if l.Kind == render.LineHeaderUser && l.Msg != cur {
			v.top = n
			v.clamp(height)
			return
		}
	}
}

// jumpMessage moves to the next (dir 1) or previous (dir -1) place a message
// starts. A folded run counts as one message, and tool output belongs to
// its call. Going back from the middle of a message finds its start first.
func (v *viewerModel) jumpMessage(dir, height int) {
	cur := v.messageAtTop()
	for n := v.top + dir; n >= 0 && n < len(v.lines); n += dir {
		if v.startsMessage(n) && (dir < 0 || v.lines[n].Msg != cur) {
			v.top = n
			v.clamp(height)
			return
		}
	}
}

// startsMessage is whether line n is the first line of a message.
func (v viewerModel) startsMessage(n int) bool {
	msg := v.lines[n].Msg
	if msg < 0 || v.msgs[msg].Kind == session.KindToolResult {
		return false
	}
	for p := n - 1; p >= 0; p-- {
		if v.lines[p].Msg >= 0 {
			return v.lines[p].Msg != msg
		}
	}
	return true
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
	case "o":
		var imgs []session.Image
		for n := v.top; n < len(v.lines) && n < v.top+height; n++ {
			if l := v.lines[n]; l.Msg >= 0 && len(v.msgs[l.Msg].Images) > 0 {
				imgs = v.msgs[l.Msg].Images
				break
			}
		}
		if len(imgs) == 0 {
			return "no image on screen", nil, false
		}
		opened, err := openImages(imgs)
		if err != nil {
			return "could not open image: " + err.Error(), nil, false
		}
		return fmt.Sprintf("opened %d image(s)", opened), nil, false
	case "e":
		return v.toggleFold(height), nil, false
	case "tab":
		return v.selectFold(1, height), nil, false
	case "shift+tab":
		return v.selectFold(-1, height), nil, false
	case "i":
		id := v.info.ID()
		return "copied session id " + id, copyToClipboard(id), false
	case "y":
		i := v.messageAtTop()
		if i < 0 {
			return "", nil, false
		}
		text := render.MessageText(v.msgs[i])
		return fmt.Sprintf("copied message (%d chars)", len(text)), copyToClipboard(text), false
	case "Y":
		text := render.PlainText(v.msgs, v.info.Source, v.disp, 100)
		return fmt.Sprintf("copied transcript (%d chars)", len(text)), copyToClipboard(text), false
	case "v":
		return "", openInEditor(render.PlainText(v.msgs, v.info.Source, v.disp, 100)), false
	case "enter":
		if v.focus.msg >= 0 {
			return v.toggleFold(height), nil, false
		}
		v.scroll(1, height)
	case "down", "j":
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
	case "}":
		v.jumpMessage(1, height)
	case "{":
		v.jumpMessage(-1, height)
	case "t":
		anchor := v.messageAtTop()
		v.disp.Tools = (v.disp.Tools + 1) % render.ToolModes
		v.rebuild(anchor)
		v.clamp(height)
		return "tools: " + v.disp.Tools.String(), nil, false
	case "T":
		anchor := v.messageAtTop()
		v.disp.Thinking = !v.disp.Thinking
		v.rebuild(anchor)
		v.clamp(height)
		return "thinking: " + onOff(v.disp.Thinking), nil, false
	case "m":
		anchor := v.messageAtTop()
		v.disp.Meta = !v.disp.Meta
		v.rebuild(anchor)
		v.clamp(height)
		return "context: " + onOff(v.disp.Meta), nil, false
	}
	return "", nil, false
}

// focusLine is the line holding the selection, or -1.
func (v viewerModel) focusLine() int {
	if v.focus.msg < 0 {
		return -1
	}
	for n, l := range v.lines {
		if l.Fold == v.focus.kind && l.Msg == v.focus.msg && l.Arg == v.focus.arg {
			return n
		}
	}
	return -1
}

// selectFold moves the selection to the next (dir 1) or previous (dir -1)
// foldable line, scrolling it into view. From nothing it starts at the top
// of the screen.
func (v *viewerModel) selectFold(dir, height int) string {
	from := v.focusLine()
	if from < v.top || from >= v.top+height {
		from = v.top - 1
		if dir < 0 {
			from = v.top + height
		}
	}
	for n := from + dir; n >= 0 && n < len(v.lines); n += dir {
		if l := v.lines[n]; l.Fold != render.FoldNone {
			v.focus = focusRef{l.Fold, l.Msg, l.Arg}
			if n < v.top || n >= v.top+height {
				v.top = n - height/3
				v.clamp(height)
			}
			return ""
		}
	}
	return "no more tool calls"
}

// toggleFold opens or closes the selected run or call. With nothing
// selected it takes the first foldable line on screen.
func (v *viewerModel) toggleFold(height int) string {
	if n := v.focusLine(); n < 0 || n < v.top || n >= v.top+height {
		v.focus = noFocus
		if msg := v.selectFold(1, height); msg != "" {
			return "no tool calls on screen"
		}
	}
	n := v.focusLine()
	if n < 0 {
		return ""
	}
	return v.openLine(n, height)
}

// openLine toggles the fold at line n and keeps that line where it was on
// screen, so the page does not jump under the reader.
func (v *viewerModel) openLine(n, height int) string {
	l := v.lines[n]
	row := n - v.top
	switch l.Fold {
	case render.FoldImage:
		v.focus = focusRef{l.Fold, l.Msg, l.Arg}
		imgs := v.msgs[l.Msg].Images
		if l.Arg >= len(imgs) {
			return ""
		}
		if _, err := openImages(imgs[l.Arg : l.Arg+1]); err != nil {
			return "could not open image: " + err.Error()
		}
		return fmt.Sprintf("opened image %d", l.Arg+1)
	case render.FoldGroup:
		v.disp.Expanded[l.Msg] = !v.disp.Expanded[l.Msg]
	case render.FoldCall:
		v.disp.Calls[l.Msg] = !v.disp.Calls[l.Msg]
	default:
		return ""
	}
	v.focus = focusRef{l.Fold, l.Msg, l.Arg}
	v.rebuild(-1)
	if nn := v.focusLine(); nn >= 0 {
		v.top = nn - row
	}
	v.clamp(height)
	return ""
}

// click acts on a mouse click at body row row and column col: it opens a
// link, or selects and toggles the foldable line.
//
// A link opens in the browser. On a line that also folds, a bare click
// folds it, so the link needs a modifier key held.
func (v *viewerModel) click(row, col, height int, modified bool) string {
	n := v.top + row
	if row < 0 || row >= height || n >= len(v.lines) {
		return ""
	}
	l := v.lines[n]
	links := render.FindLinks(l.Text)
	if k := render.LinkAt(l.Text, links, col); k >= 0 && (l.Fold == render.FoldNone || modified) {
		if err := openURL(links[k].Url); err != nil {
			return "could not open link: " + err.Error()
		}
		return "opened " + links[k].Url
	}
	if l.Fold == render.FoldNone {
		return ""
	}
	return v.openLine(n, height)
}

// hover records where the mouse is, as a body row (-1 when it is outside
// the body) and a column.
func (v *viewerModel) hover(row, col, height int) {
	if row < 0 || row >= height {
		row = -1
	}
	v.hoverRow, v.hoverCol = row, col
}

// clickableAt is whether the mouse is over a link or a foldable line.
func (v viewerModel) clickableAt() bool {
	if v.hoverRow < 0 {
		return false
	}
	return v.clickableAtRow(v.top+v.hoverRow, v.hoverCol)
}

// clickableAtRow is clickableAt for line n at screen column col.
func (v viewerModel) clickableAtRow(n, col int) bool {
	if n < 0 || n >= len(v.lines) {
		return false
	}
	l := v.lines[n]
	return l.Fold != render.FoldNone || render.LinkAt(l.Text, render.FindLinks(l.Text), col) >= 0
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

// paste adds pasted text to the search, as if it were typed.
func (v *viewerModel) paste(text string, height int) {
	if !v.searching || text == "" {
		return
	}
	v.input += text
	v.top = v.savedTop
	v.setQuery(v.input, true, height)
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
	if l.Kind == render.LineBlank {
		return ""
	}
	if l.Fold != render.FoldNone && (n == v.top+v.hoverRow && v.hoverRow >= 0 ||
		v.focus.kind == l.Fold && v.focus.msg == l.Msg && v.focus.arg == l.Arg) {
		return styleFocus.Render(l.Text)
	}
	if l.Kind == render.LineHeaderUser {
		name, rest, _ := strings.Cut(l.Text, "  ")
		return styleUser.Render(name) + styleDim.Render("  "+rest)
	}
	hi := styleMatch
	if len(v.matches) > 0 && v.matches[v.current] == n {
		hi = styleMatchCur
	}
	base := v.baseStyle(l)
	links := render.FindLinks(l.Text)
	hot := -1
	if len(links) > 0 && v.hoverRow >= 0 && n == v.top+v.hoverRow {
		hot = render.LinkAt(l.Text, links, v.hoverCol)
	}
	return paintLinks(l.Text, l.Spans, links, hot, base, v.terms, hi)
}

func (v viewerModel) baseStyle(l render.Line) lipgloss.Style {
	switch l.Kind {
	case render.LineHeaderUser:
		return styleUser
	case render.LineHeaderAgent:
		return sourceStyle(v.info.Source).Bold(true)
	case render.LineHeaderOther:
		return styleDim.Bold(true)
	case render.LineThinking:
		return styleThinking
	case render.LineToolCall:
		return styleTool
	case render.LineToolOut:
		return styleToolOut
	case render.LineToolErr:
		return styleError
	case render.LineMeta:
		return styleMeta
	case render.LineFold:
		return styleFold
	case render.LineGroup:
		return styleGroup
	case render.LineGroupErr:
		return styleGroupErr
	case render.LineRule:
		return styleRule
	case render.LineCode:
		return styleCode
	case render.LinePasted:
		return styleDim
	case render.LinePasteHead:
		return styleDim.Italic(true)
	case render.LineImage:
		return styleAccent
	}
	return lipgloss.NewStyle()
}

func (v viewerModel) header() string {
	return styleTitle.Render(v.info.Title) + "  " + activityLabel(v.live, 0)
}

// currentPrompt is the first line of the prompt the top of the screen is
// under, so a long answer never loses the question it belongs to.
func (v viewerModel) currentPrompt() string {
	at := v.messageAtTop()
	for i := min(at, len(v.msgs)-1); i >= 0; i-- {
		if v.msgs[i].Kind == session.KindUser {
			for _, b := range render.UserBlocks(v.msgs[i].Text) {
				if !b.Pasted && len(b.Lines) > 0 {
					return strings.Join(strings.Fields(b.Lines[0]), " ")
				}
			}
			return "(pasted text)"
		}
	}
	return ""
}

// turn is which prompt the top of the screen is in, and how many there are.
func (v viewerModel) turn() (cur, total int) {
	at := v.messageAtTop()
	for i, m := range v.msgs {
		if m.Kind == session.KindUser {
			total++
			if i <= at {
				cur = total
			}
		}
	}
	return max(cur, min(1, total)), total
}

// details is the line under the title: who, where, when, how long, and how
// far down you are.
func (v viewerModel) details(height int) string {
	cur, prompts := v.turn()
	started := v.info.Started
	if len(v.msgs) > 0 && !v.msgs[0].Time.IsZero() {
		started = v.msgs[0].Time
	}
	parts := []string{
		sourceStyle(v.info.Source).Bold(true).Render(string(v.info.Source)),
		styleDim.Render(v.info.ID()),
		styleDim.Render(fmt.Sprintf("turn %d/%d", cur, prompts)),
		styleDim.Render(v.position(height)),
	}
	if p := v.currentPrompt(); p != "" {
		parts = append(parts, styleUser.Render("you: ")+styleDim.Render(p))
	}
	parts = append(parts,
		styleDim.Render(started.Local().Format("Jan _2 2006 15:04")),
		styleDim.Render(homeShort(v.info.CWD)),
	)
	return strings.Join(parts, styleDim.Render("  "))
}

func (v viewerModel) position(height int) string {
	if len(v.lines) <= height {
		return "all"
	}
	return fmt.Sprintf("%d%%", min(100, (v.top+height)*100/len(v.lines)))
}

// scrollbar is one cell per body row: a thumb sized and placed to show
// which part of the transcript is on screen. Nil when it all fits.
func (v viewerModel) scrollbar(height int) []string {
	total := len(v.lines)
	if total <= height || height < 2 {
		return nil
	}
	thumb := max(1, height*height/total)
	start := v.top * (height - thumb) / max(1, total-height)
	bar := make([]string, height)
	for r := range bar {
		if r >= start && r < start+thumb {
			bar[r] = styleDim.Render("█")
		} else {
			bar[r] = styleRule.Render("│")
		}
	}
	return bar
}

// highlight styles text with base, and every case-insensitive occurrence of
// a term with hi.
func highlight(text string, terms []string, base, hi lipgloss.Style) string {
	return paint(text, nil, base, terms, hi)
}

// paint styles text with base, adds bold and code styling from spans, and
// shows every case-insensitive occurrence of a term in hi.
func paint(text string, spans []render.Span, base lipgloss.Style, terms []string, hi lipgloss.Style) string {
	return paintLinks(text, spans, nil, -1, base, terms, hi)
}

// paintLinks is paint with web links: each is drawn as a link and wrapped
// in an OSC 8 hyperlink, so terminals that support it underline it under
// the mouse and open it on cmd-click. hot is the index of the link under
// the mouse, drawn underlined, or -1.
func paintLinks(text string, spans []render.Span, links []render.LinkSpan, hot int, base lipgloss.Style, terms []string, hi lipgloss.Style) string {
	if len(spans) == 0 && len(terms) == 0 && len(links) == 0 {
		return base.Render(text)
	}
	const marked render.Attr = 1 << 7
	attrs := make([]render.Attr, len(text))
	linkOf := make([]int, len(text)) // 1 + index into links, 0 for none
	for _, sp := range spans {
		for k := sp.Start; k < sp.End && k < len(attrs); k++ {
			attrs[k] |= sp.Attr
		}
	}
	for n, l := range links {
		for k := l.Start; k < l.End && k < len(attrs); k++ {
			attrs[k] |= render.AttrLink
			if n == hot {
				attrs[k] |= render.AttrHot
			}
			linkOf[k] = n + 1
		}
	}
	if lower := strings.ToLower(text); len(lower) == len(text) {
		for _, t := range terms {
			for from := 0; ; {
				i := strings.Index(lower[from:], t)
				if i < 0 {
					break
				}
				for k := from + i; k < from+i+len(t); k++ {
					attrs[k] |= marked
				}
				from += i + len(t)
			}
		}
	}
	var b strings.Builder
	for start := 0; start < len(text); {
		end := start
		for end < len(text) && attrs[end] == attrs[start] && linkOf[end] == linkOf[start] {
			end++
		}
		// Never split inside a multi-byte rune.
		for end < len(text) && !utf8.RuneStart(text[end]) {
			end++
		}
		style := base
		switch a := attrs[start]; {
		case a&marked != 0:
			style = hi
		case a&render.AttrHot != 0:
			style = styleLinkHot
		case a&render.AttrLink != 0:
			style = styleLink
		case a&render.AttrCode != 0:
			style = styleCodeInline
		case a&render.AttrBold != 0:
			style = base.Bold(true)
		}
		seg := style.Render(text[start:end])
		if n := linkOf[start]; n > 0 {
			seg = ansi.SetHyperlink(links[n-1].Url) + seg + ansi.ResetHyperlink()
		}
		b.WriteString(seg)
		start = end
	}
	return b.String()
}
