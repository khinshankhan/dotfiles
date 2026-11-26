package main

import (
	"strings"
	"testing"

	"github.com/khinshankhan/boswell/session"
)

func testMessages() []session.Message {
	return []session.Message{
		{Kind: session.KindUser, Text: "first question about apples"},
		{Kind: session.KindAssistant, Text: "an answer"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "ls", Text: "ls"},
		{Kind: session.KindToolResult, Name: "Bash", Text: strings.Repeat("out\n", 20)},
		{Kind: session.KindUser, Text: "second question about oranges"},
		{Kind: session.KindAssistant, Text: "another answer about apples"},
	}
}

func newTestViewer() viewerModel {
	return newViewer(session.Info{Source: session.Claude}, testMessages(), 80)
}

func TestJumpUserMovesBetweenPrompts(t *testing.T) {
	v := newTestViewer()
	v.jumpUser(1, 5)
	if got := v.messageAtTop(); got != 4 {
		t.Fatalf("after ] message at top = %d, want 4", got)
	}
	v.jumpUser(-1, 5)
	if got := v.messageAtTop(); got != 0 {
		t.Fatalf("after [ message at top = %d, want 0", got)
	}
}

func TestTogglesKeepTheTopMessage(t *testing.T) {
	v := newTestViewer()
	v.jumpUser(1, 5)
	v.disp.tools = toolsHidden
	v.rebuild(v.messageAtTop())
	if got := v.messageAtTop(); got != 4 {
		t.Errorf("message at top = %d, want 4", got)
	}
}

func TestSearchFindsAndStepsThroughMatches(t *testing.T) {
	v := newTestViewer()
	v.setQuery("apples", true, 5)
	if len(v.matches) != 2 {
		t.Fatalf("matches = %d, want 2", len(v.matches))
	}
	first := v.matches[v.current]
	v.stepMatch(1, 5)
	if v.matches[v.current] == first {
		t.Error("n did not move to the next match")
	}
	v.stepMatch(1, 5)
	if v.matches[v.current] != first {
		t.Error("n did not wrap around")
	}
}

func TestHighlightKeepsText(t *testing.T) {
	got := highlight("Hello, wörld ünïcode", []string{"wörld", "hello"}, styleDim, styleMatch)
	if !strings.Contains(stripANSI(got), "Hello, wörld ünïcode") {
		t.Errorf("highlight altered the text: %q", got)
	}
}

func stripANSI(s string) string {
	var b strings.Builder
	for i := 0; i < len(s); i++ {
		if s[i] == 0x1b {
			for i < len(s) && s[i] != 'm' {
				i++
			}
			continue
		}
		b.WriteByte(s[i])
	}
	return b.String()
}
