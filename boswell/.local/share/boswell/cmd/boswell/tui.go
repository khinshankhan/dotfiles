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
	viewer        *viewerModel
	status        string
	err           error
}

type loadedMsg struct {
	info session.Info
	msgs []session.Message
	err  error
}

func loadSession(info session.Info) tea.Cmd {
	return func() tea.Msg {
		msgs, err := session.Load(info)
		return loadedMsg{info: info, msgs: msgs, err: err}
	}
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
		if m.viewer != nil {
			m.viewer.width = m.width
			m.viewer.rebuild(m.viewer.messageAtTop())
			m.viewer.clamp(m.bodyHeight())
		}
	case sessionsMsg:
		m.err = msg.err
		m.list.setSessions(msg.infos)
	case loadedMsg:
		if msg.err != nil {
			m.status = "could not open session: " + msg.err.Error()
			break
		}
		v := newViewer(msg.info, msg.msgs, m.width)
		v.clamp(m.bodyHeight())
		m.viewer = &v
		m.status = ""
	case tea.KeyPressMsg:
		if msg.String() == "ctrl+c" {
			return m, tea.Quit
		}
		m.status = ""
		if m.viewer != nil {
			return m.updateViewer(msg)
		}
		return m.updateList(msg)
	}
	return m, nil
}

func (m model) updateList(msg tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	if m.list.mode == inputNone {
		switch msg.String() {
		case "q":
			return m, tea.Quit
		case "enter":
			if info, ok := m.list.selected(); ok {
				return m, loadSession(info)
			}
			return m, nil
		}
	} else if msg.String() == "enter" {
		m.list.update(msg, m.bodyHeight())
		if info, ok := m.list.selected(); ok {
			return m, loadSession(info)
		}
		return m, nil
	}
	m.list.update(msg, m.bodyHeight())
	return m, nil
}

func (m model) updateViewer(msg tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	status, cmd, back := m.viewer.update(msg, m.bodyHeight())
	if back {
		m.viewer = nil
		return m, nil
	}
	m.status = status
	return m, cmd
}

func (m model) View() tea.View {
	var b strings.Builder
	var body []string
	if m.viewer != nil {
		b.WriteString(m.viewer.header() + "\n")
		if s := m.viewer.searchStatus(); s != "" {
			b.WriteString(s + "\n")
		} else {
			b.WriteString(styleDim.Render(m.viewer.position(m.bodyHeight())) + "\n")
		}
		body = m.viewer.viewLines(m.bodyHeight())
	} else {
		b.WriteString(styleTitle.Render("boswell") + "  " + styleDim.Render(m.list.status()) + "\n")
		b.WriteString(m.inputLine() + "\n")
		body = m.list.viewRows(m.width, m.bodyHeight())
	}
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
	if m.status != "" {
		return styleStatus.Render(m.status)
	}
	if m.viewer != nil {
		if m.viewer.searching {
			return "type to search  enter keep  esc cancel"
		}
		return "j/k scroll  / search  [/] prompt  t tools  T thinking  m context  y copy  q back"
	}
	if m.list.mode == inputFilter {
		return "type to filter  enter keep  esc clear"
	}
	return "j/k move  / filter  tab agent  q quit"
}
