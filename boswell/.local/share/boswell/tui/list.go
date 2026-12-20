package tui

import (
	"fmt"
	"strings"
	"time"

	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

type inputMode int

const (
	inputNone   inputMode = iota
	inputFilter           // typing narrows the list as you go
	inputSearch           // typing a query to search session contents
)

// row is one entry of the session list.
type row struct {
	info session.Info
	hit  *session.Hit // set while showing content search results
}

// listModel is the session picker.
type listModel struct {
	home    string
	height  int // screen rows the list gets
	all     []session.Info
	rows    []row
	cursor  int
	offset  int
	filter  string
	source  session.Source // "" shows every agent
	mode    inputMode
	loading bool

	// live is which sessions are running; openOnly hides the rest.
	live     session.Live
	openOnly bool

	// Content search. query is what was last submitted; hits is nil until
	// results arrive, and pending is set while they are being computed.
	query   string
	input   string
	hits    map[string]session.Hit
	pending bool

	// counts is how many sessions each tab would show under the current
	// filter and search, keyed by agent ("" is the All tab.)
	counts map[session.Source]int
}

func newList(home string) listModel {
	return listModel{home: home, loading: true}
}

func (l *listModel) setSessions(infos []session.Info) {
	l.all = infos
	l.loading = false
	l.refilter()
}

// refilter rebuilds the visible rows from the filter and source toggle,
// keeping the cursor on the same session, and on screen, when it is still
// visible.
func (l *listModel) refilter() {
	var keep string
	if l.cursor < len(l.rows) {
		keep = l.rows[l.cursor].info.Path
	}
	terms := session.Terms(l.filter)
	l.rows = l.rows[:0]
	l.counts = map[session.Source]int{}
	for _, in := range l.all {
		hay := strings.ToLower(string(in.Source) + " " + l.shortCWD(in.CWD) + " " + in.Title + " " + in.ID())
		ok := true
		for _, t := range terms {
			if !strings.Contains(hay, t) {
				ok = false
				break
			}
		}
		var hit *session.Hit
		if l.hits != nil {
			h, found := l.hits[in.Path]
			if !found {
				continue
			}
			hit = &h
		}
		if !ok || (l.openOnly && !l.activity(in).Open()) {
			continue
		}
		l.counts[""]++
		l.counts[in.Source]++
		if l.source != "" && in.Source != l.source {
			continue
		}
		l.rows = append(l.rows, row{info: in, hit: hit})
	}
	l.cursor = 0
	for i, r := range l.rows {
		if r.info.Path == keep {
			l.cursor = i
			break
		}
	}
	l.scrollIntoView()
}

func (l listModel) activity(in session.Info) session.Activity {
	return l.live.Activity(in, time.Now())
}

// setLive swaps in fresh running-session info. The rows only need
// rebuilding when open-only is on and the set of open sessions changed.
func (l *listModel) setLive(live session.Live) {
	l.live = live
	if !l.openOnly {
		return
	}
	was, ok := l.selected()
	cursor, offset := l.cursor, l.offset
	l.refilter()
	// When the selected session has closed, stay in its place rather than
	// jump to the top of the list.
	if now, _ := l.selected(); ok && now.Path != was.Path {
		l.cursor, l.offset = max(0, min(cursor, len(l.rows)-1)), offset
		l.scrollIntoView()
	}
}

func (l listModel) shortCWD(cwd string) string {
	if l.home != "" && strings.HasPrefix(cwd, l.home) {
		return "~" + strings.TrimPrefix(cwd, l.home)
	}
	return cwd
}

func (l listModel) selected() (session.Info, bool) {
	if l.cursor < 0 || l.cursor >= len(l.rows) {
		return session.Info{}, false
	}
	return l.rows[l.cursor].info, true
}

func (l *listModel) move(delta int) {
	if len(l.rows) == 0 {
		return
	}
	l.cursor = max(0, min(len(l.rows)-1, l.cursor+delta))
	l.scrollIntoView()
}

// rowHeight is how many screen lines one row takes: a title and a line of
// details, plus a snippet for search results, and a blank spacer.
func (l listModel) rowHeight() int {
	if l.hits != nil {
		return 4
	}
	return 3
}

// setHeight changes how many screen rows the list gets.
func (l *listModel) setHeight(height int) {
	l.height = height
	l.scrollIntoView()
}

// perPage is how many sessions fit on screen.
func (l listModel) perPage() int {
	return max(1, l.height/l.rowHeight())
}

// scrollIntoView moves the offset as little as it can to show the cursor
// without leaving empty space under the last row.
func (l *listModel) scrollIntoView() {
	per := l.perPage()
	if l.cursor < l.offset {
		l.offset = l.cursor
	}
	if l.cursor >= l.offset+per {
		l.offset = l.cursor - per + 1
	}
	l.offset = max(0, min(l.offset, len(l.rows)-per))
}

// setHits shows the sessions a content search found, or clears the search
// when hits is empty and query is blank.
func (l *listModel) setHits(query string, hits []session.Hit) {
	l.pending = false
	l.query = query
	l.hits = make(map[string]session.Hit, len(hits))
	for _, h := range hits {
		l.hits[h.Info.Path] = h
	}
	l.refilter()
}

func (l *listModel) clearSearch() {
	l.query, l.hits, l.pending = "", nil, false
	l.refilter()
}

// selectedHit is the search hit under the cursor, if searching.
func (l listModel) selectedHit() *session.Hit {
	if l.cursor < 0 || l.cursor >= len(l.rows) {
		return nil
	}
	return l.rows[l.cursor].hit
}

var sourceCycle = []session.Source{"", session.Claude, session.Codex, session.Pi, session.Agy}

// cycleSource moves to the next (dir 1) or previous (dir -1) tab.
func (l *listModel) cycleSource(dir int) {
	for i, s := range sourceCycle {
		if s == l.source {
			l.setSource(sourceCycle[(i+dir+len(sourceCycle))%len(sourceCycle)])
			return
		}
	}
}

func (l *listModel) setSource(src session.Source) {
	l.source = src
	l.cursor = 0
	l.refilter()
}

// tabBar draws the agent tabs with their counts, the active one marked.
func (l listModel) tabBar() string {
	var parts []string
	for _, src := range sourceCycle {
		name := "all"
		if src != "" {
			name = string(src)
		}
		label := fmt.Sprintf("%s %d", name, l.counts[src])
		switch {
		case src == l.source:
			style := styleSelected.Reverse(true)
			if src != "" {
				style = sourceStyle(src).Bold(true).Reverse(true)
			}
			parts = append(parts, style.Render(" "+label+" "))
		case src == "":
			parts = append(parts, styleDim.Render(" "+label+" "))
		default:
			parts = append(parts, sourceStyle(src).Render(" "+label+" "))
		}
	}
	return strings.Join(parts, " ")
}

// paste adds pasted text to whichever input is open.
func (l *listModel) paste(text string) {
	switch l.mode {
	case inputSearch:
		l.input += text
	case inputFilter:
		l.filter += text
		l.refilter()
	}
}

// oneLine turns pasted text into a single line: inputs have no newlines.
func oneLine(s string) string {
	return strings.Join(strings.Fields(s), " ")
}

// update handles a key while the list has focus. It returns a query when
// the person submitted a content search.
func (l *listModel) update(msg tea.KeyPressMsg) (submit string) {
	page := l.perPage()
	if l.mode == inputSearch {
		switch msg.String() {
		case "enter":
			l.mode = inputNone
			if q := strings.TrimSpace(l.input); q != "" {
				l.pending = true
				return q
			}
			l.clearSearch()
		case "esc":
			l.mode = inputNone
		case "backspace":
			if r := []rune(l.input); len(r) > 0 {
				l.input = string(r[:len(r)-1])
			}
		case "ctrl+u":
			l.input = ""
		default:
			if t := msg.Key().Text; t != "" {
				l.input += t
			}
		}
		return ""
	}
	if l.mode == inputFilter {
		switch msg.String() {
		case "enter":
			l.mode = inputNone
		case "esc":
			l.mode = inputNone
			l.filter = ""
			l.refilter()
		case "backspace":
			if r := []rune(l.filter); len(r) > 0 {
				l.filter = string(r[:len(r)-1])
				l.refilter()
			}
		case "ctrl+u":
			l.filter = ""
			l.refilter()
		case "up", "ctrl+p":
			l.move(-1)
		case "down", "ctrl+n":
			l.move(1)
		default:
			if t := msg.Key().Text; t != "" {
				l.filter += t
				l.refilter()
			}
		}
		return ""
	}
	switch msg.String() {
	case "up", "k":
		l.move(-1)
	case "down", "j":
		l.move(1)
	case "pgup", "ctrl+b":
		l.move(-page)
	case "pgdown", "ctrl+f":
		l.move(page)
	case "ctrl+u":
		l.move(-page / 2)
	case "ctrl+d":
		l.move(page / 2)
	case "home", "g":
		l.cursor, l.offset = 0, 0
	case "end", "G":
		l.move(len(l.rows))
	case "/":
		l.mode = inputFilter
	case "o":
		l.openOnly = !l.openOnly
		l.refilter()
	case "s":
		l.mode = inputSearch
		l.input = l.query
	case "tab", "right", "l":
		l.cycleSource(1)
	case "shift+tab", "left", "H":
		l.cycleSource(-1)
	case "1":
		l.setSource("")
	case "2":
		l.setSource(session.Claude)
	case "3":
		l.setSource(session.Codex)
	case "4":
		l.setSource(session.Pi)
	case "5":
		l.setSource(session.Agy)
	case "esc":
		if l.hits != nil || l.pending {
			l.clearSearch()
		}
		if l.filter != "" {
			l.filter = ""
			l.refilter()
		}
	}
	return ""
}

// viewRows draws the visible slice of the list, at most l.height lines.
func (l listModel) viewRows(width int) []string {
	if l.loading {
		return []string{styleDim.Render("indexing sessions...")}
	}
	if l.pending {
		return []string{styleDim.Render(fmt.Sprintf("searching %d sessions for %q...", len(l.all), l.input))}
	}
	if len(l.rows) == 0 {
		return []string{styleDim.Render("no sessions match")}
	}
	const ageW, srcW = 9, 6
	terms := session.Terms(l.query)
	var out []string
	for i := l.offset; i < len(l.rows) && len(out) < l.height; i++ {
		in := l.rows[i].info
		marker, title := "  ", lipgloss.NewStyle().Render(fit(in.Title, width-4))
		if i == l.cursor {
			marker = styleAccent.Render("> ")
			title = styleSelected.Render(fit(in.Title, width-4))
		}
		out = append(out, marker+title)

		const idW, stateW = 8, 6
		pathW := max(10, width-4-srcW-stateW-ageW-idW-8)
		out = append(out, "  "+
			sourceStyle(in.Source).Render(fit(string(in.Source), srcW))+"  "+
			activityLabel(l.activity(in), stateW)+"  "+
			styleDim.Render(fit(formatAge(in.Modified), ageW))+"  "+
			styleDim.Render(fit(fitTail(l.shortCWD(in.CWD), pathW), pathW))+"  "+
			styleDim.Render(in.ID()[:min(idW, len(in.ID()))]))

		if h := l.rows[i].hit; h != nil {
			count := ""
			switch {
			case h.Conversation > 1:
				count = fmt.Sprintf("  (%d messages)", h.Conversation)
			case h.Conversation == 0:
				count = "  (tool output only)"
			}
			snippet := ansi.Truncate(h.Snippet, max(10, width-4-ansi.StringWidth(count)), "...")
			out = append(out, "  "+styleDim.Render("| ")+highlight(snippet, terms, styleDim, styleMatch)+styleDim.Render(count))
		}
		out = append(out, "")
	}
	if len(out) > l.height {
		out = out[:l.height]
	}
	return out
}

// activityLabel is the marker for an open session, padded to w columns (when
// w is not 0) so the columns after it line up whether or not it is open.
func activityLabel(a session.Activity, w int) string {
	pad := func(s string) string {
		if w == 0 {
			return s
		}
		return fit(s, w)
	}
	switch a {
	case session.Busy:
		return styleBusy.Render(pad("● busy"))
	case session.Idle:
		return styleLive.Render(pad("● open"))
	case session.Recent:
		return styleLive.Render(pad("● live"))
	}
	return pad("")
}

// formatAge is how long ago t was, coarse enough to scan down a column.
func formatAge(t time.Time) string {
	d := time.Since(t)
	switch {
	case d < time.Minute:
		return "just now"
	case d < time.Hour:
		return fmt.Sprintf("%dm ago", int(d.Minutes()))
	case d < 24*time.Hour:
		return fmt.Sprintf("%dh ago", int(d.Hours()))
	case d < 14*24*time.Hour:
		return fmt.Sprintf("%dd ago", int(d.Hours()/24))
	case d < 365*24*time.Hour:
		return t.Local().Format("Jan _2")
	}
	return t.Local().Format("2006-01-02")
}

func (l listModel) status() string {
	parts := []string{fmt.Sprintf("%d sessions", len(l.rows))}
	if l.openOnly {
		parts = append(parts, "open only")
	}
	if l.hits != nil {
		parts = append(parts, fmt.Sprintf("matching %q", l.query))
	}
	return strings.Join(parts, "  ")
}
