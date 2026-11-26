package main

import (
	"strings"

	tea "charm.land/bubbletea/v2"
	"github.com/khinshankhan/boswell/session"
)

// model is the root of the TUI. It owns the window size and decides which
// screen has focus.
type model struct {
	home          string
	width, height int
	list          listModel
	err           error
}

type sessionsMsg struct {
	infos []session.Info
	err   error
}

func newModel(home string) model {
	return model{home: home, list: newList(home)}
}

func (m model) Init() tea.Cmd {
	home := m.home
	return func() tea.Msg {
		infos, err := session.Discover(session.DefaultRoots(home))
		return sessionsMsg{infos: infos, err: err}
	}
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
		m.list.scrollIntoView(m.bodyHeight())
	case sessionsMsg:
		m.err = msg.err
		m.list.setSessions(msg.infos)
	case tea.KeyPressMsg:
		if msg.String() == "ctrl+c" {
			return m, tea.Quit
		}
		if m.list.mode == inputNone && (msg.String() == "q") {
			return m, tea.Quit
		}
		m.list.update(msg, m.bodyHeight())
	}
	return m, nil
}

func (m model) View() tea.View {
	var b strings.Builder
	b.WriteString(styleTitle.Render("boswell") + "  " + styleDim.Render(m.list.status()) + "\n")
	b.WriteString(m.inputLine() + "\n")
	body := m.list.viewRows(m.width, m.bodyHeight())
	for len(body) < m.bodyHeight() {
		body = append(body, "")
	}
	b.WriteString(strings.Join(body, "\n") + "\n")
	b.WriteString(styleDim.Render(m.footer()))
	v := tea.NewView(b.String())
	v.AltScreen = true
	v.WindowTitle = "boswell"
	return v
}

func (m model) inputLine() string {
	switch {
	case m.err != nil:
		return styleError.Render(m.err.Error())
	case m.list.mode == inputFilter:
		return styleAccent.Render("/ ") + m.list.filter + styleAccent.Render("_")
	case m.list.filter != "":
		return styleDim.Render("/ ") + m.list.filter + styleDim.Render("  (esc clears)")
	}
	return ""
}

func (m model) footer() string {
	if m.list.mode == inputFilter {
		return "type to filter  enter keep  esc clear"
	}
	return "j/k move  / filter  tab agent  q quit"
}
