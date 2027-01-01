package render

import (
	"testing"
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
		got := FindLinks(in)
		if len(got) != 1 || got[0].Url != want {
			t.Errorf("findLinks(%q) = %+v, want %q", in, got, want)
		}
	}
	if got := FindLinks("ftp://example.com or just https://"); len(got) != 0 {
		t.Errorf("only real web links count: %+v", got)
	}
}

func TestLinkAtUsesScreenColumns(t *testing.T) {
	text := "  go to https://example.com now"
	links := FindLinks(text)
	if LinkAt(text, links, 3) != -1 {
		t.Error("column before the link matched")
	}
	if LinkAt(text, links, 8) != 0 || LinkAt(text, links, 25) != 0 {
		t.Error("columns inside the link should match")
	}
	if LinkAt(text, links, 28) != -1 {
		t.Error("column after the link matched")
	}
}
