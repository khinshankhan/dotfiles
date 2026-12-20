package tui

import (
	"strings"
	"testing"

	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/render"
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

func TestBracesStepThroughMessages(t *testing.T) {
	// The grouped fixture is a prompt (0), a run of three calls (1 to 6)
	// and an answer (7).
	tests := []struct {
		name  string
		tools render.ToolMode
		keys  string
		want  int
	}{
		{"next is the folded run as one stop", render.ToolsGrouped, "}", 1},
		{"then the answer", render.ToolsGrouped, "}}", 7},
		{"stays on the last message", render.ToolsGrouped, "}}}", 7},
		{"back to the run", render.ToolsGrouped, "}}{", 1},
		{"stays on the first message", render.ToolsGrouped, "}{{", 0},
		{"from inside a message to its own start", render.ToolsGrouped, "}}j{", 7},
		{"output is not a stop of its own", render.ToolsFull, "}}", 3},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// One row tall, so the last message can reach the top.
			v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
			v.disp.Tools = tt.tools
			v.rebuild(0)
			for _, k := range tt.keys {
				v.update(key(string(k)), 1)
			}
			if got := v.messageAtTop(); got != tt.want {
				t.Errorf("message at top = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestNextMessageFromTheTopSkipsThePromptOnScreen(t *testing.T) {
	// A freshly opened transcript starts on the rule above the first prompt.
	v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
	v.update(key("}"), 1)
	if got := v.messageAtTop(); got != 1 {
		t.Errorf("message at top = %d, want 1", got)
	}
}

func TestTogglesKeepTheTopMessage(t *testing.T) {
	v := newTestViewer()
	v.jumpUser(1, 5)
	v.disp.Tools = render.ToolsHidden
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

func TestScrollbarAndTurn(t *testing.T) {
	var msgs []session.Message
	for range 10 {
		msgs = append(msgs, session.Message{Kind: session.KindUser, Text: "q"}, session.Message{Kind: session.KindAssistant, Text: "a"})
	}
	v := newViewer(session.Info{Source: session.Claude}, msgs, 80)
	if bar := v.scrollbar(len(v.lines) + 1); bar != nil {
		t.Error("scrollbar shown although everything fits")
	}
	const height = 10
	bar := v.scrollbar(height)
	if len(bar) != height || !strings.Contains(bar[0], "█") {
		t.Fatalf("scrollbar at the top = %q", bar)
	}
	v.top = len(v.lines) - height
	bar = v.scrollbar(height)
	if !strings.Contains(bar[height-1], "█") {
		t.Errorf("scrollbar at the bottom = %q", bar)
	}
	v.jumpUser(1, height)
	if cur, total := v.turn(); total != 10 || cur < 1 {
		t.Errorf("turn = %d/%d", cur, total)
	}
}

func TestEToggleOpensGroupOnScreen(t *testing.T) {
	v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
	if msg := v.toggleFold(20); msg != "" {
		t.Fatalf("toggle: %q", msg)
	}
	if !strings.Contains(lineTexts(v.lines), "$ Bash  ls") {
		t.Error("group did not open")
	}
	v.toggleFold(20)
	if strings.Contains(lineTexts(v.lines), "$ Bash  ls") {
		t.Error("group did not close again")
	}
}

func TestOpenOneCallOfARun(t *testing.T) {
	v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
	v.toggleFold(30) // opens the run
	if got := lineTexts(v.lines); strings.Contains(got, "needle in output") {
		t.Fatalf("output should stay folded until its call is opened:\n%s", got)
	}
	if msg := v.selectFold(1, 30); msg != "" {
		t.Fatalf("select next: %q", msg)
	}
	v.toggleFold(30) // opens the first call
	got := lineTexts(v.lines)
	if !strings.Contains(got, "| needle in output") {
		t.Errorf("the selected call should show its output:\n%s", got)
	}
	if strings.Contains(got, "| x") {
		t.Errorf("the other calls should stay folded:\n%s", got)
	}
}

func TestClickTogglesFoldableLine(t *testing.T) {
	v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
	row := -1
	for n, l := range v.lines {
		if l.Fold == render.FoldGroup {
			row = n - v.top
		}
	}
	v.click(row, 0, 30, false)
	if !strings.Contains(lineTexts(v.lines), "$ Bash  ls") {
		t.Error("click did not open the run")
	}
	v.click(0, 0, 30, false) // a header line: nothing happens
}

func TestHoverFollowsTheMouse(t *testing.T) {
	v := newViewer(session.Info{Source: session.Claude}, groupedFixture(), 80)
	v.hover(3, 5, 20)
	if v.hoverRow != 3 {
		t.Errorf("hoverRow = %d", v.hoverRow)
	}
	v.hover(25, 5, 20)
	if v.hoverRow != -1 {
		t.Errorf("hover outside the body should clear, got %d", v.hoverRow)
	}
}

func TestPaintMakesLinksClickableInTheTerminal(t *testing.T) {
	text := "open https://example.com/a now"
	out := paintLinks(text, nil, render.FindLinks(text), -1, styleDim, nil, styleMatch)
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
		if strings.Contains(l.Text, "localhost.invalid/x") {
			promptRow = n
		}
		if l.Fold == render.FoldGroup {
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

func groupedFixture() []session.Message {
	return []session.Message{
		{Kind: session.KindUser, Text: "go"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "ls", CallID: "1"},
		{Kind: session.KindToolResult, CallID: "1", Text: "needle in output"},
		{Kind: session.KindToolCall, Name: "Read", Summary: "/a", CallID: "2"},
		{Kind: session.KindToolResult, CallID: "2", Text: "x"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "false", CallID: "3"},
		{Kind: session.KindToolResult, CallID: "3", Text: "boom", IsError: true},
		{Kind: session.KindAssistant, Text: "done"},
	}
}

func lineTexts(ls []render.Line) string {
	var out []string
	for _, l := range ls {
		out = append(out, l.Text)
	}
	return strings.Join(out, "\n")
}
