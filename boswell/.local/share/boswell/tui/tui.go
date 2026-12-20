// Package tui is the interactive session browser: a filterable list of
// sessions and a transcript viewer, built on Bubble Tea.
package tui

import (
	"fmt"
	"strings"
	"time"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

// model is the root of the TUI. It owns the window size and decides which
// screen has focus.
type model struct {
	home          string
	width, height int
	list          listModel
	viewer        *viewerModel
	status        string
	err           error
	// resume is set when the person asked to reopen a session; main prints
	// it after the TUI has restored the terminal.
	resume string

	// noMouse turns off mouse capture, which gives the terminal's own text
	// selection back.
	noMouse bool

	// pointer is the mouse cursor shape last asked for: "pointer" over a
	// link or a foldable line, "default" otherwise, "" before any request.
	pointer string
}

type loadedMsg struct {
	info session.Info
	msgs []session.Message
	err  error
	// hit is set when the session was opened from search results, so the
	// viewer can jump to the match.
	hit   *session.Hit
	query string
}

// liveMsg carries a fresh reading of which sessions are running.
type liveMsg struct{ live session.Live }

type tickMsg struct{}

const liveInterval = 5 * time.Second

func readLive(home string) tea.Cmd {
	return func() tea.Msg { return liveMsg{live: session.LiveSessions(home)} }
}

func tick() tea.Cmd {
	return tea.Tick(liveInterval, func(time.Time) tea.Msg { return tickMsg{} })
}

type searchedMsg struct {
	query string
	hits  []session.Hit
}

func loadSession(info session.Info, hit *session.Hit, query string) tea.Cmd {
	return func() tea.Msg {
		msgs, err := session.Load(info)
		return loadedMsg{info: info, msgs: msgs, err: err, hit: hit, query: query}
	}
}

func searchSessions(infos []session.Info, query string) tea.Cmd {
	return func() tea.Msg {
		return searchedMsg{query: query, hits: session.Search(infos, query)}
	}
}

type sessionsMsg struct {
	infos []session.Info
	err   error
	live  session.Live
}

func newModel(home string) model {
	return model{home: home, list: newList(home)}
}

func (m model) Init() tea.Cmd {
	home := m.home
	return tea.Batch(func() tea.Msg {
		infos, err := session.Discover(session.DefaultRoots(home))
		return sessionsMsg{infos: infos, err: err, live: session.LiveSessions(home)}
	}, tick())
}

// bodyHeight is how many screen rows the list or transcript gets: the full
// height less the header, input line and footer.
func (m model) bodyHeight() int {
	return max(1, m.height-3)
}

func (m model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.WindowSizeMsg:
		m.width, m.height = msg.Width, msg.Height
		m.list.setHeight(m.bodyHeight())
		if m.viewer != nil {
			m.viewer.width = m.width - 2
			m.viewer.rebuild(m.viewer.messageAtTop())
			m.viewer.clamp(m.bodyHeight())
		}
	case sessionsMsg:
		m.err = msg.err
		m.list.live = msg.live
		m.list.setSessions(msg.infos)
	case tickMsg:
		return m, tea.Batch(readLive(m.home), tick())
	case liveMsg:
		m.list.setLive(msg.live)
		if m.viewer != nil {
			m.viewer.live = m.list.activity(m.viewer.info)
		}
	case searchedMsg:
		// A newer search may have replaced this one while it ran.
		if m.list.pending && msg.query == strings.TrimSpace(m.list.input) {
			m.list.setHits(msg.query, msg.hits)
		}
	case loadedMsg:
		if msg.err != nil {
			m.status = "could not open session: " + msg.err.Error()
			break
		}
		v := newViewer(msg.info, msg.msgs, m.width-2)
		v.live = m.list.activity(msg.info)
		if msg.hit != nil && msg.hit.Message >= 0 {
			v.top = v.lineOfMessage(msg.hit.Message)
			v.setQuery(msg.query, true, m.bodyHeight())
		}
		v.clamp(m.bodyHeight())
		m.viewer = &v
		m.status = ""
	case editedMsg:
		if msg.err != nil {
			m.status = "editor: " + msg.err.Error()
		}
	case tea.MouseWheelMsg:
		const notch = 3
		if m.viewer != nil {
			m.viewer.hover(msg.Y-2, msg.X, m.bodyHeight())
		}
		switch msg.Button {
		case tea.MouseWheelUp:
			m.wheel(-1, notch)
		case tea.MouseWheelDown:
			m.wheel(1, notch)
		}
		return m, m.pointerCmd()
	case tea.MouseClickMsg:
		// The transcript starts below the two header rows.
		if m.viewer != nil && msg.Button == tea.MouseLeft {
			m.status = m.viewer.click(msg.Y-2, msg.X, m.bodyHeight(), msg.Mod != 0)
		}
	case tea.MouseMotionMsg:
		if m.viewer != nil {
			m.viewer.hover(msg.Y-2, msg.X, m.bodyHeight())
		}
		return m, m.pointerCmd()
	case tea.PasteMsg:
		if m.typing() {
			text := oneLine(msg.Content)
			if m.viewer != nil {
				m.viewer.paste(text, m.bodyHeight())
			} else {
				m.list.paste(text)
			}
		}
	case tea.KeyPressMsg:
		if msg.String() == "ctrl+c" {
			return m, tea.Quit
		}
		if msg.String() == "M" && !m.typing() {
			m.noMouse = !m.noMouse
			if m.noMouse {
				m.status = "mouse off: drag to select text (M to turn back on)"
			} else {
				m.status = "mouse on: wheel scrolls (M to turn off and select text)"
			}
			return m, nil
		}
		m.status = ""
		if m.viewer != nil {
			return m.updateViewer(msg)
		}
		return m.updateList(msg)
	}
	return m, nil
}

// pointerCmd switches the mouse cursor to a hand over anything clickable
// and back, in terminals that support it (others ignore the request).
func (m *model) pointerCmd() tea.Cmd {
	want := "default"
	if m.viewer != nil && !m.noMouse && m.viewer.clickableAt() {
		want = "pointer"
	}
	if want == m.pointer || (m.pointer == "" && want == "default") {
		return nil
	}
	m.pointer = want
	return tea.Raw(ansi.SetPointerShape(want))
}

// typing is whether keys are going into an input rather than commands.
func (m model) typing() bool {
	if m.viewer != nil {
		return m.viewer.searching
	}
	return m.list.mode != inputNone
}

// wheel scrolls the transcript, or moves the list selection.
func (m *model) wheel(dir, notch int) {
	if m.viewer != nil {
		m.viewer.scroll(dir*notch, m.bodyHeight())
		return
	}
	if m.list.mode == inputNone {
		m.list.move(dir)
	}
}

func (m model) updateList(msg tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	prev := m.list.mode
	if prev == inputNone && msg.String() == "q" {
		return m, tea.Quit
	}
	if prev == inputNone && msg.String() == "r" {
		if info, ok := m.list.selected(); ok {
			return m.requestResume(info)
		}
		return m, nil
	}
	if prev == inputNone && msg.String() == "i" {
		if info, ok := m.list.selected(); ok {
			m.status = "copied session id " + info.ID()
			return m, copyToClipboard(info.ID())
		}
		return m, nil
	}
	submit := m.list.update(msg)
	if submit != "" {
		return m, searchSessions(m.list.all, submit)
	}
	if msg.String() == "enter" && prev != inputSearch {
		if info, ok := m.list.selected(); ok {
			return m, loadSession(info, m.list.selectedHit(), m.list.query)
		}
	}
	return m, nil
}

// requestResume copies the resume command, then quits so main can print it
// where the shell can run or paste it.
func (m model) requestResume(info session.Info) (tea.Model, tea.Cmd) {
	m.resume = info.ResumeCommand()
	return m, tea.Sequence(copyToClipboard(m.resume), tea.Quit)
}

func (m model) updateViewer(msg tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	if !m.viewer.searching && msg.String() == "r" {
		return m.requestResume(m.viewer.info)
	}
	status, cmd, back := m.viewer.update(msg, m.bodyHeight())
	if back {
		m.viewer = nil
		return m, m.pointerCmd()
	}
	m.status = status
	return m, cmd
}

func (m model) View() tea.View {
	var top [2]string
	var body []string
	if m.viewer != nil {
		top[0] = m.viewer.header()
		if s := m.viewer.searchStatus(); s != "" {
			top[1] = s
		} else {
			top[1] = m.viewer.details(m.bodyHeight())
		}
		body = m.viewer.viewLines(m.bodyHeight())
		if bar := m.viewer.scrollbar(m.bodyHeight()); bar != nil && m.width > 2 {
			for len(body) < len(bar) {
				body = append(body, "")
			}
			for r := range body {
				body[r] = fit(ansi.Truncate(body[r], m.width-2, ""), m.width-2) + " " + bar[r]
			}
		}
	} else {
		top[0] = styleTitle.Render("boswell") + "  " + m.list.tabBar()
		top[1] = m.inputLine()
		body = m.list.viewRows(m.width)
	}
	for len(body) < m.bodyHeight() {
		body = append(body, "")
	}
	lines := append(top[:], body...)
	lines = append(lines, styleDim.Render(m.footer()))
	// Clip every row to the window so a narrow terminal never wraps one.
	for i, l := range lines {
		if m.width > 0 {
			lines[i] = ansi.Truncate(l, m.width, "")
		}
	}
	v := tea.NewView(strings.Join(lines, "\n"))
	v.AltScreen = true
	if !m.noMouse {
		v.MouseMode = tea.MouseModeAllMotion
	}
	v.WindowTitle = "boswell"
	return v
}

func (m model) inputLine() string {
	switch {
	case m.err != nil:
		return styleError.Render(m.err.Error())
	case m.list.mode == inputSearch:
		return styleAccent.Render("search contents: ") + m.list.input + styleAccent.Render("_")
	case m.list.mode == inputFilter:
		return styleAccent.Render("/ ") + m.list.filter + styleAccent.Render("_")
	case m.list.filter != "":
		return styleDim.Render("/ ") + m.list.filter + styleDim.Render("  (esc clears)")
	}
	return styleDim.Render(m.list.status())
}

func (m model) footer() string {
	if m.status != "" {
		return styleStatus.Render(m.status)
	}
	if m.viewer != nil {
		if m.viewer.searching {
			return "type to search  enter keep  esc cancel"
		}
		return "j/k scroll  [/] prompt  tab select  e fold/unfold  / search  t tools  T think  m context  y copy  v editor  i id  r resume  q back"
	}
	switch m.list.mode {
	case inputFilter:
		return "type to filter  up/down move  enter open  esc clear"
	case inputSearch:
		return "words must all appear  enter search  esc cancel"
	}
	return "j/k move  enter open  / filter  s search contents  o open only  tab/1-5 agent  i id  r resume  q quit"
}

// Run opens the browser and returns when the person quits. If they asked
// for a resume command it is printed to stdout, so a shell wrapper can run it.
func Run(home string) error {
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
