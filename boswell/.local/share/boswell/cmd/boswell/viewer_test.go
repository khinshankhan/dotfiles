package main

import (
	"strings"
	"testing"
	"time"

	"github.com/charmbracelet/x/ansi"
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

func TestInlineStripsMarkersAndKeepsSpans(t *testing.T) {
	text, spans := inline("a **bold** and `code` x")
	if text != "a bold and code x" {
		t.Fatalf("text = %q", text)
	}
	if len(spans) != 2 || text[spans[0].start:spans[0].end] != "bold" || spans[0].attr != attrBold ||
		text[spans[1].start:spans[1].end] != "code" || spans[1].attr != attrCode {
		t.Errorf("spans = %+v", spans)
	}
	if got, _ := inline("2 ** 3 and a lone ` tick"); got != "2 ** 3 and a lone ` tick" {
		t.Errorf("unpaired markers changed: %q", got)
	}
}

func TestMarkdownHangsBulletsAndDropsFences(t *testing.T) {
	lines := markdown("- a long bullet that has to wrap onto a second line\n```\ncode here\n```\n## Title", 24)
	var texts []string
	for _, l := range lines {
		texts = append(texts, l.text)
	}
	if texts[0] != "- a long bullet that has" || texts[1] != "  to wrap onto a second" {
		t.Errorf("bullet lines = %q", texts)
	}
	last := lines[len(lines)-1]
	if last.text != "Title" || len(last.spans) != 1 || last.spans[0].attr != attrBold {
		t.Errorf("heading = %+v", last)
	}
	for _, l := range lines {
		if l.text == "code here" && l.kind != lineCode {
			t.Error("fenced code not marked as code")
		}
		if strings.HasPrefix(l.text, "```") {
			t.Error("fence kept")
		}
	}
}

func TestUserImagesShowAsPlaceholders(t *testing.T) {
	msgs := []session.Message{{Kind: session.KindUser, Text: "look", Images: []session.Image{{MediaType: "image/png", Data: make([]byte, 2048)}}}}
	lines := buildLines(msgs, session.Claude, display{}, 80)
	var found bool
	for _, l := range lines {
		if l.kind == lineImage && strings.Contains(l.text, "image 1: png, 2 KB") {
			found = true
		}
	}
	if !found {
		t.Errorf("no image placeholder in %+v", lines)
	}
}

func TestUserBlocksMarkPastesAndDropTags(t *testing.T) {
	text := "\n\nlook at this\n<pasted_content id=\"8dce\">\nline one\nline two\n</pasted_content id=\"8dce\">\nthanks\n"
	blocks := userBlocks(text)
	if len(blocks) != 3 {
		t.Fatalf("blocks = %+v", blocks)
	}
	if blocks[0].pasted || blocks[0].lines[0] != "look at this" {
		t.Errorf("typed block = %+v", blocks[0])
	}
	if !blocks[1].pasted || len(blocks[1].lines) != 2 {
		t.Errorf("pasted block = %+v", blocks[1])
	}
	if blocks[2].pasted || blocks[2].lines[0] != "thanks" {
		t.Errorf("trailing block = %+v", blocks[2])
	}
}

func TestCompactToolsReadAsAConversation(t *testing.T) {
	at := time.Date(2026, 1, 2, 3, 4, 0, 0, time.UTC)
	msgs := []session.Message{
		{Kind: session.KindUser, Time: at, Text: "fix it"},
		{Kind: session.KindAssistant, Time: at, Text: "looking"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "ls", CallID: "1"},
		{Kind: session.KindToolResult, CallID: "1", Text: "a\nb\nc"},
		{Kind: session.KindToolCall, Name: "Bash", Summary: "false", CallID: "2"},
		{Kind: session.KindToolResult, CallID: "2", Text: "boom", IsError: true},
		{Kind: session.KindAssistant, Time: at, Text: "done"},
		{Kind: session.KindUser, Time: at.Add(5 * time.Minute), Text: "thanks"},
	}
	var text []string
	agentHeaders := 0
	for _, l := range buildLines(msgs, session.Claude, display{tools: toolsCompact}, 80) {
		text = append(text, l.text)
		if l.kind == lineHeaderAgent {
			agentHeaders++
		}
	}
	all := strings.Join(text, "\n")
	if agentHeaders != 1 {
		t.Errorf("agent header shown %d times, want once per turn:\n%s", agentHeaders, all)
	}
	for _, want := range []string{"you  #1", "you  #2", "(+5m)", "3 lines", "failed", "| boom"} {
		if !strings.Contains(all, want) {
			t.Errorf("transcript is missing %q:\n%s", want, all)
		}
	}
	if strings.Contains(all, "| a") {
		t.Errorf("successful output should be collapsed in compact mode:\n%s", all)
	}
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

func lineTexts(ls []line) string {
	var out []string
	for _, l := range ls {
		out = append(out, l.text)
	}
	return strings.Join(out, "\n")
}

func TestGroupedFoldsRunsAndOpensOnDemand(t *testing.T) {
	msgs := groupedFixture()
	d := display{tools: toolsGrouped, expanded: map[int]bool{}}
	folded := lineTexts(buildLines(msgs, session.Claude, d, 80))
	if !strings.Contains(folded, "> ran 2 shell commands, read 1 file, 1 failed") {
		t.Fatalf("no summary line:\n%s", folded)
	}
	if strings.Contains(folded, "$ Bash") {
		t.Errorf("calls should be folded:\n%s", folded)
	}
	d.expanded[1] = true
	open := lineTexts(buildLines(msgs, session.Claude, d, 80))
	if !strings.Contains(open, "$ Bash  ls") || !strings.Contains(open, "| boom") {
		t.Errorf("opened group should list its calls:\n%s", open)
	}
}

func TestSearchOpensTheGroupItMatches(t *testing.T) {
	d := display{tools: toolsGrouped, expanded: map[int]bool{}, terms: []string{"needle"}}
	got := lineTexts(buildLines(groupedFixture(), session.Claude, d, 80))
	if !strings.Contains(got, "| needle in output") {
		t.Errorf("a match inside a call should open its group and the call:\n%s", got)
	}
	if strings.Contains(got, "| x") {
		t.Errorf("calls without a match should stay folded:\n%s", got)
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
		if l.fold == foldGroup {
			row = n - v.top
		}
	}
	v.click(row, 0, 30, false)
	if !strings.Contains(lineTexts(v.lines), "$ Bash  ls") {
		t.Error("click did not open the run")
	}
	v.click(0, 0, 30, false) // a header line: nothing happens
}

func TestPromptsHaveNoGutter(t *testing.T) {
	msgs := []session.Message{{Kind: session.KindUser, Text: "hello there"}}
	for _, l := range buildLines(msgs, session.Claude, display{}, 80) {
		if strings.HasPrefix(l.text, "|") {
			t.Errorf("prompt line has a gutter: %q", l.text)
		}
	}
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

func TestEachImageIsItsOwnClickTarget(t *testing.T) {
	img := session.Image{MediaType: "image/png", Data: make([]byte, 2048)}
	msgs := []session.Message{{Kind: session.KindUser, Text: "two shots", Images: []session.Image{img, img, {MediaType: "image/png"}}}}
	var args []int
	for _, l := range buildLines(msgs, session.Claude, display{}, 80) {
		if l.fold == foldImage {
			args = append(args, l.arg)
		}
	}
	if len(args) != 2 || args[0] != 0 || args[1] != 1 {
		t.Errorf("image targets = %v, want [0 1] (an image that was not stored has nothing to open)", args)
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
