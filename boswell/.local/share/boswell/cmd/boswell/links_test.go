package main

import (
	"strings"
	"testing"

	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

func TestFindLinksTrimsSentencePunctuation(t *testing.T) {
	cases := map[string]string{
		"see https://example.com/a-b.":                   "https://example.com/a-b",
		"(https://example.com/x)":                        "https://example.com/x",
		"https://en.wikipedia.org/wiki/Go_(language) ok": "https://en.wikipedia.org/wiki/Go_(language)",
		"go to http://localhost:3000/path?q=1&r=2, then": "http://localhost:3000/path?q=1&r=2",
		"[link](https://example.com/y)":                  "https://example.com/y",
		"ticket https://linear.app/numeralhq/issue/P-1;": "https://linear.app/numeralhq/issue/P-1",
	}
	for in, want := range cases {
		got := findLinks(in)
		if len(got) != 1 || got[0].url != want {
			t.Errorf("findLinks(%q) = %+v, want %q", in, got, want)
		}
	}
	if got := findLinks("ftp://example.com or just https://"); len(got) != 0 {
		t.Errorf("only real web links count: %+v", got)
	}
}

func TestLinkAtUsesScreenColumns(t *testing.T) {
	text := "  go to https://example.com now"
	links := findLinks(text)
	if linkAt(text, links, 3) != -1 {
		t.Error("column before the link matched")
	}
	if linkAt(text, links, 8) != 0 || linkAt(text, links, 25) != 0 {
		t.Error("columns inside the link should match")
	}
	if linkAt(text, links, 28) != -1 {
		t.Error("column after the link matched")
	}
}

func TestPaintMakesLinksClickableInTheTerminal(t *testing.T) {
	text := "open https://example.com/a now"
	out := paintLinks(text, nil, findLinks(text), -1, styleDim, nil, styleMatch)
	if !strings.Contains(out, ansi.SetHyperlink("https://example.com/a")) || !strings.Contains(out, ansi.ResetHyperlink()) {
		t.Errorf("no OSC 8 hyperlink in %q", out)
	}
	if got := ansi.Strip(out); got != text {
		t.Errorf("visible text changed: %q", got)
	}
}

func TestClickOnALinkOpensItButFoldsWinOnFoldLines(t *testing.T) {
	msgs := []session.Message{
		{Kind: session.KindUser, Text: "https://localhost.invalid/x"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "curl https://localhost.invalid/y", CallID: "1"},
	}
	v := newViewer(session.Info{Source: session.Claude}, msgs, 80)
	promptRow, callRow := -1, -1
	for n, l := range v.lines {
		if strings.Contains(l.text, "localhost.invalid/x") {
			promptRow = n
		}
		if l.fold == foldGroup {
			callRow = n
		}
	}
	if !v.clickableAtRow(promptRow, 6) {
		t.Error("a link in a prompt should be clickable")
	}
	if got := v.click(callRow, 0, 30, false); strings.HasPrefix(got, "opened") {
		t.Errorf("a bare click on a folding line should fold, got %q", got)
	}
}
