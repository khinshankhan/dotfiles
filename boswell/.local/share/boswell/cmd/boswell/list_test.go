package main

import (
	"testing"
	"time"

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
	for range 4 {
		l.cycleSource()
		seen = append(seen, l.source)
	}
	want := []session.Source{session.Claude, session.Codex, session.Pi, ""}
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
