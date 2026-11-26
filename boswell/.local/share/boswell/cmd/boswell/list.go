package main

import (
	"fmt"
	"strings"
	"time"

	tea "charm.land/bubbletea/v2"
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
	all     []session.Info
	rows    []row
	cursor  int
	offset  int
	filter  string
	source  session.Source // "" shows every agent
	mode    inputMode
	loading bool

	// Content search. query is what was last submitted; hits is nil until
	// results arrive, and pending is set while they are being computed.
	query   string
	input   string
	hits    map[string]session.Hit
	pending bool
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
// keeping the cursor on the same session when it is still visible.
func (l *listModel) refilter() {
	var keep string
	if l.cursor < len(l.rows) {
		keep = l.rows[l.cursor].info.Path
	}
	terms := session.Terms(l.filter)
	l.rows = l.rows[:0]
	for _, in := range l.all {
		if l.source != "" && in.Source != l.source {
			continue
		}
		hay := strings.ToLower(string(in.Source) + " " + l.shortCWD(in.CWD) + " " + in.Title)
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
		if ok {
			l.rows = append(l.rows, row{info: in, hit: hit})
		}
	}
	l.cursor = 0
	for i, r := range l.rows {
		if r.info.Path == keep {
			l.cursor = i
			break
		}
	}
	l.offset = 0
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

func (l *listModel) move(delta, height int) {
	if len(l.rows) == 0 {
		return
	}
	l.cursor = max(0, min(len(l.rows)-1, l.cursor+delta))
	l.scrollIntoView(height)
}

// rowHeight is how many screen lines one row takes: search results carry a
// snippet on a second line.
func (l listModel) rowHeight() int {
	if l.hits != nil {
		return 2
	}
	return 1
}

func (l *listModel) scrollIntoView(height int) {
	per := max(1, height/l.rowHeight())
	if l.cursor < l.offset {
		l.offset = l.cursor
	}
	if l.cursor >= l.offset+per {
		l.offset = l.cursor - per + 1
	}
	l.offset = max(0, l.offset)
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

var sourceCycle = []session.Source{"", session.Claude, session.Codex, session.Pi}

func (l *listModel) cycleSource() {
	for i, s := range sourceCycle {
		if s == l.source {
			l.source = sourceCycle[(i+1)%len(sourceCycle)]
			break
		}
	}
	l.refilter()
}

// update handles a key while the list has focus. bodyHeight is the number
// of rows on screen. It returns a query when the person submitted a
// content search.
func (l *listModel) update(msg tea.KeyPressMsg, bodyHeight int) (submit string) {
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
			l.move(-1, bodyHeight)
		case "down", "ctrl+n":
			l.move(1, bodyHeight)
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
		l.move(-1, bodyHeight)
	case "down", "j":
		l.move(1, bodyHeight)
	case "pgup", "ctrl+b":
		l.move(-bodyHeight, bodyHeight)
	case "pgdown", "ctrl+f":
		l.move(bodyHeight, bodyHeight)
	case "ctrl+u":
		l.move(-bodyHeight/2, bodyHeight)
	case "ctrl+d":
		l.move(bodyHeight/2, bodyHeight)
	case "home", "g":
		l.cursor, l.offset = 0, 0
	case "end", "G":
		l.move(len(l.rows), bodyHeight)
	case "/":
		l.mode = inputFilter
	case "s":
		l.mode = inputSearch
		l.input = l.query
	case "tab":
		l.cycleSource()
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

// viewRows draws the visible slice of the list, bodyHeight lines tall.
func (l listModel) viewRows(width, bodyHeight int) []string {
	if l.loading {
		return []string{styleDim.Render("indexing sessions...")}
	}
	if l.pending {
		return []string{styleDim.Render(fmt.Sprintf("searching %d sessions for %q...", len(l.all), l.input))}
	}
	if len(l.rows) == 0 {
		return []string{styleDim.Render("no sessions match")}
	}
	const dateW, srcW = 12, 6
	cwdW := min(34, max(12, width/4))
	titleW := max(10, width-2-dateW-srcW-cwdW-6)

	terms := session.Terms(l.query)
	var out []string
	for i := l.offset; i < len(l.rows) && len(out) < bodyHeight; i++ {
		in := l.rows[i].info
		cursor := "  "
		title := styleDim.Render(fit(in.Title, titleW))
		if i == l.cursor {
			cursor = styleAccent.Render("> ")
			title = styleSelected.Render(fit(in.Title, titleW))
		}
		out = append(out, cursor+
			styleDim.Render(fit(formatWhen(in.Modified), dateW))+"  "+
			sourceStyle(in.Source).Render(fit(string(in.Source), srcW))+"  "+
			styleDim.Render(fitTail(l.shortCWD(in.CWD), cwdW))+"  "+
			title)
		if h := l.rows[i].hit; h != nil && len(out) < bodyHeight {
			count := ""
			if h.Count > 1 {
				count = styleDim.Render(fmt.Sprintf("  (%d matches)", h.Count))
			}
			out = append(out, "    "+highlight(ansi.Truncate(h.Snippet, max(10, width-20), "..."), terms, styleDim, styleMatch)+count)
		}
	}
	return out
}

// formatWhen is a short, fixed-width-friendly timestamp.
func formatWhen(t time.Time) string {
	t = t.Local()
	now := time.Now()
	switch {
	case t.YearDay() == now.YearDay() && t.Year() == now.Year():
		return "today " + t.Format("15:04")
	case now.Sub(t) < 180*24*time.Hour:
		return t.Format("Jan _2 15:04")
	}
	return t.Format("2006-01-02")
}

func (l listModel) status() string {
	parts := []string{fmt.Sprintf("%d sessions", len(l.rows))}
	if len(l.rows) != len(l.all) {
		parts[0] = fmt.Sprintf("%d of %d sessions", len(l.rows), len(l.all))
	}
	if l.hits != nil {
		parts = append(parts, fmt.Sprintf("matching %q", l.query))
	}
	if l.source != "" {
		parts = append(parts, string(l.source)+" only")
	}
	return strings.Join(parts, "  ")
}
