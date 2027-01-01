package render

import (
	"strings"
	"testing"
)

func rows(segs []seg) []string {
	var out []string
	for _, s := range segs {
		out = append(out, s.text)
	}
	return out
}

func TestWrapWordsKeepsIdsWhole(t *testing.T) {
	got := rows(wrapWords("tickets PROD-3345 and PROD-3375 done", 20))
	want := []string{"tickets PROD-3345", "and PROD-3375 done"}
	if strings.Join(got, "|") != strings.Join(want, "|") {
		t.Fatalf("rows = %q, want %q", got, want)
	}
}

func TestWrapWordsKeepsIndentAndOffsets(t *testing.T) {
	src := "    indented words that need wrapping here"
	segs := wrapWords(src, 20)
	if !strings.HasPrefix(segs[0].text, "    indented") {
		t.Fatalf("indent lost: %q", rows(segs))
	}
	for _, s := range segs {
		if src[s.off:s.off+len(s.text)] != s.text {
			t.Errorf("offset %d does not point at %q", s.off, s.text)
		}
		if len(s.text) > 20 {
			t.Errorf("row too wide: %q", s.text)
		}
	}
}

func TestWrapWordsBlankAndHugeWord(t *testing.T) {
	if got := rows(wrapWords("", 10)); len(got) != 1 || got[0] != "" {
		t.Errorf("blank = %q", got)
	}
	for _, r := range rows(wrapWords(strings.Repeat("x", 25), 10)) {
		if len(r) > 10 {
			t.Errorf("row too wide: %q", r)
		}
	}
}

func TestMarkdownStylesRunsThatCrossRows(t *testing.T) {
	ls := markdown("aaa bbb **bold text here** ccc", 12)
	bold := 0
	for _, l := range ls {
		for _, sp := range l.spans {
			if sp.Attr == AttrBold {
				bold += sp.End - sp.Start
			}
		}
		if strings.Contains(l.text, "*") {
			t.Errorf("raw marker left on a row: %q", l.text)
		}
	}
	// The space where the row breaks is not drawn, so it is not counted.
	if want := len("boldtexthere") + 1; bold != want {
		t.Errorf("bold covers %d columns, want %d: %+v", bold, want, ls)
	}
}
