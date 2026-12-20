package tui

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

func testList() listModel {
	l := newList("/home/u")
	l.setSessions([]session.Info{
		{Source: session.Claude, Path: "/a", CWD: "/home/u/app", Title: "fix login bug", Modified: time.Now()},
		{Source: session.Codex, Path: "/b", CWD: "/home/u/api", Title: "add retries", Modified: time.Now()},
		{Source: session.Pi, Path: "/c", CWD: "/home/u/app", Title: "refactor login", Modified: time.Now()},
	})
	return l
}

func TestFilterMatchesEveryWordAcrossFields(t *testing.T) {
	l := testList()
	l.filter = "app login"
	l.refilter()
	if len(l.rows) != 2 {
		t.Fatalf("rows = %d, want 2", len(l.rows))
	}
	l.filter = "codex"
	l.refilter()
	if len(l.rows) != 1 || l.rows[0].info.Path != "/b" {
		t.Fatalf("rows = %+v", l.rows)
	}
}

func TestCycleSourceVisitsEveryAgentThenAll(t *testing.T) {
	l := testList()
	var seen []session.Source
	for range 5 {
		l.cycleSource(1)
		seen = append(seen, l.source)
	}
	want := []session.Source{session.Claude, session.Codex, session.Pi, session.Agy, ""}
	for i := range want {
		if seen[i] != want[i] {
			t.Fatalf("cycle = %v, want %v", seen, want)
		}
	}
}

func TestSearchResultsRestrictTheList(t *testing.T) {
	l := testList()
	l.setHits("login", []session.Hit{{Info: l.all[2], Snippet: "login"}})
	if len(l.rows) != 1 || l.rows[0].info.Path != "/c" || l.rows[0].hit == nil {
		t.Fatalf("rows = %+v", l.rows)
	}
	l.clearSearch()
	if len(l.rows) != 3 {
		t.Errorf("clearing the search left %d rows", len(l.rows))
	}
}

func TestCursorStaysOnSessionAcrossRefilter(t *testing.T) {
	l := testList()
	l.cursor = 1
	l.filter = "a"
	l.refilter()
	if got := l.rows[l.cursor].info.Path; got != "/b" {
		t.Errorf("cursor moved to %s", got)
	}
}

func TestTabCountsIgnoreTheActiveTab(t *testing.T) {
	l := testList()
	l.setSource(session.Claude)
	if l.counts[""] != 3 || l.counts[session.Codex] != 1 || len(l.rows) != 1 {
		t.Errorf("counts = %v rows = %d", l.counts, len(l.rows))
	}
	l.filter = "login"
	l.refilter()
	if l.counts[""] != 2 || l.counts[session.Codex] != 0 {
		t.Errorf("counts under filter = %v", l.counts)
	}
}

func TestOpenOnlyKeepsRunningSessions(t *testing.T) {
	l := newList("/home/u")
	old := time.Now().Add(-time.Hour)
	l.live = session.Live{"abc": session.Busy}
	l.setSessions([]session.Info{
		{Source: session.Claude, Path: "/p/abc.jsonl", Title: "running", Modified: old},
		{Source: session.Claude, Path: "/p/def.jsonl", Title: "closed", Modified: old},
	})
	l.openOnly = true
	l.refilter()
	if len(l.rows) != 1 || l.rows[0].info.Title != "running" {
		t.Fatalf("rows = %+v", l.rows)
	}
	l.filter = "def"
	l.openOnly = false
	l.refilter()
	if len(l.rows) != 1 || l.rows[0].info.Title != "closed" {
		t.Fatalf("filtering by session id: rows = %+v", l.rows)
	}
}

// manySessions is n sessions titled "session 0" to "session n-1", the even
// ones from Claude and the odd ones from Codex.
func manySessions(n int) []session.Info {
	var infos []session.Info
	for i := range n {
		src := session.Claude
		if i%2 == 1 {
			src = session.Codex
		}
		infos = append(infos, session.Info{Source: src, Path: fmt.Sprintf("/s/%d", i), Title: fmt.Sprintf("session %d", i), Modified: time.Now()})
	}
	return infos
}

func TestSelectionStaysOnScreenWhenTheRowsChange(t *testing.T) {
	// 18 rows fit 5 sessions; session 30 is far below the first screen.
	tests := []struct {
		name   string
		change func(m *model)
		want   string
	}{
		{"typing a filter", func(m *model) { press(m, "/", "s") }, "session 30"},
		{"clearing a filter", func(m *model) { press(m, "/", "3", "0", "esc") }, "session 30"},
		{"sessions going live", func(m *model) {
			live := session.Live{}
			for i := range 40 {
				live[fmt.Sprint(i)] = session.Busy
			}
			m.list.openOnly = true
			next, _ := m.Update(liveMsg{live: live})
			*m = next.(model)
		}, "session 30"},
		{"switching tab", func(m *model) { press(m, "2") }, "session 0"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			m := testModel(80, 18)
			m.list.setSessions(manySessions(40))
			m.list.move(30)
			tt.change(&m)
			got := ansi.Strip(m.View().Content)
			if !strings.Contains(got, "> "+tt.want+" ") {
				t.Errorf("no selected row %q on screen:\n%s", tt.want, got)
			}
		})
	}
}

func TestSelectionKeepsItsPlaceWhenItsSessionCloses(t *testing.T) {
	open := func(ids ...int) session.Live {
		live := session.Live{}
		for _, i := range ids {
			live[fmt.Sprint(i)] = session.Busy
		}
		return live
	}
	tests := []struct {
		name   string
		cursor int
		live   session.Live
		want   string
	}{
		{"the next one takes its row", 2, open(0, 1, 3, 4), "session 3"},
		{"the last row falls back one", 4, open(0, 1, 2, 3), "session 3"},
		{"still open, it stays selected", 2, open(1, 2, 3, 4), "session 2"},
		{"others opening do not move it", 2, open(0, 1, 2, 3, 4, 5), "session 2"},
		{"none left", 2, open(), ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			m := testModel(80, 18)
			m.list.openOnly = true
			m.list.live = open(0, 1, 2, 3, 4)
			// Claude's, and last written long ago, so only live says which are open.
			infos := manySessions(6)
			for i := range infos {
				infos[i].Source, infos[i].Modified = session.Claude, time.Now().Add(-time.Hour)
			}
			m.list.setSessions(infos)
			m.list.move(tt.cursor)
			next, _ := m.Update(liveMsg{live: tt.live})
			got, _ := next.(model).list.selected()
			if got.Title != tt.want {
				t.Errorf("selected %q, want %q", got.Title, tt.want)
			}
		})
	}
}

// testModel is the browser in a window of the given size, with no sessions.
func testModel(width, height int) model {
	next, _ := newModel("/home/u").Update(tea.WindowSizeMsg{Width: width, Height: height})
	return next.(model)
}

// press sends keys through the root model, as the terminal would.
func press(m *model, keys ...string) {
	for _, k := range keys {
		next, _ := m.Update(key(k))
		*m = next.(model)
	}
}

func key(s string) tea.KeyPressMsg {
	switch s {
	case "esc":
		return tea.KeyPressMsg{Code: tea.KeyEscape}
	case "enter":
		return tea.KeyPressMsg{Code: tea.KeyEnter}
	}
	return tea.KeyPressMsg{Code: []rune(s)[0], Text: s}
}

func TestEnterOpensTheSelectedSessionWhileFiltering(t *testing.T) {
	m := testModel(80, 18)
	log := filepath.Join(t.TempDir(), "abc.jsonl")
	if err := os.WriteFile(log, []byte(`{"type":"user","message":{"role":"user","content":"hello there"}}`+"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	m.list.setSessions([]session.Info{
		{Source: session.Codex, Path: "/b", Title: "other"},
		{Source: session.Claude, Path: log, Title: "wanted"},
	})
	press(&m, "/", "w", "a", "n")
	next, cmd := m.Update(key("enter"))
	if cmd == nil {
		t.Fatal("enter did not open anything")
	}
	next, _ = next.Update(cmd())
	if got := ansi.Strip(next.View().Content); !strings.Contains(got, "hello there") {
		t.Errorf("the transcript is not on screen:\n%s", got)
	}
	// Leaving the transcript goes back to the list, still filtered.
	next, _ = next.Update(key("q"))
	if got := ansi.Strip(next.View().Content); !strings.Contains(got, "> wanted") || strings.Contains(got, "other") {
		t.Errorf("the filtered list did not come back:\n%s", got)
	}
}
