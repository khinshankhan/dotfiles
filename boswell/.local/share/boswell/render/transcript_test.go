package render

import (
	"strings"
	"testing"
	"time"

	"github.com/khinshankhan/boswell/session"
)

func TestInlineStripsMarkersAndKeepsSpans(t *testing.T) {
	text, spans := inline("a **bold** and `code` x")
	if text != "a bold and code x" {
		t.Fatalf("text = %q", text)
	}
	if len(spans) != 2 || text[spans[0].Start:spans[0].End] != "bold" || spans[0].Attr != AttrBold ||
		text[spans[1].Start:spans[1].End] != "code" || spans[1].Attr != AttrCode {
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
	if last.text != "Title" || len(last.spans) != 1 || last.spans[0].Attr != AttrBold {
		t.Errorf("heading = %+v", last)
	}
	for _, l := range lines {
		if l.text == "code here" && l.kind != LineCode {
			t.Error("fenced code not marked as code")
		}
		if strings.HasPrefix(l.text, "```") {
			t.Error("fence kept")
		}
	}
}

func TestUserImagesShowAsPlaceholders(t *testing.T) {
	msgs := []session.Message{{Kind: session.KindUser, Text: "look", Images: []session.Image{{MediaType: "image/png", Data: make([]byte, 2048)}}}}
	lines := BuildLines(msgs, session.Claude, Display{}, 80)
	var found bool
	for _, l := range lines {
		if l.Kind == LineImage && strings.Contains(l.Text, "image 1: png, 2 KB") {
			found = true
		}
	}
	if !found {
		t.Errorf("no image placeholder in %+v", lines)
	}
}

func TestUserBlocksMarkPastesAndDropTags(t *testing.T) {
	text := "\n\nlook at this\n<pasted_content id=\"8dce\">\nline one\nline two\n</pasted_content id=\"8dce\">\nthanks\n"
	blocks := UserBlocks(text)
	if len(blocks) != 3 {
		t.Fatalf("blocks = %+v", blocks)
	}
	if blocks[0].Pasted || blocks[0].Lines[0] != "look at this" {
		t.Errorf("typed block = %+v", blocks[0])
	}
	if !blocks[1].Pasted || len(blocks[1].Lines) != 2 {
		t.Errorf("pasted block = %+v", blocks[1])
	}
	if blocks[2].Pasted || blocks[2].Lines[0] != "thanks" {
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
	for _, l := range BuildLines(msgs, session.Claude, Display{Tools: ToolsCompact}, 80) {
		text = append(text, l.Text)
		if l.Kind == LineHeaderAgent {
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

func lineTexts(ls []Line) string {
	var out []string
	for _, l := range ls {
		out = append(out, l.Text)
	}
	return strings.Join(out, "\n")
}

func TestGroupedFoldsRunsAndOpensOnDemand(t *testing.T) {
	msgs := groupedFixture()
	d := Display{Tools: ToolsGrouped, Expanded: map[int]bool{}}
	folded := lineTexts(BuildLines(msgs, session.Claude, d, 80))
	if !strings.Contains(folded, "> ran 2 shell commands, read 1 file, 1 failed") {
		t.Fatalf("no summary line:\n%s", folded)
	}
	if strings.Contains(folded, "$ Bash") {
		t.Errorf("calls should be folded:\n%s", folded)
	}
	d.Expanded[1] = true
	open := lineTexts(BuildLines(msgs, session.Claude, d, 80))
	if !strings.Contains(open, "$ Bash  ls") || !strings.Contains(open, "| boom") {
		t.Errorf("opened group should list its calls:\n%s", open)
	}
}

func TestSearchOpensTheGroupItMatches(t *testing.T) {
	d := Display{Tools: ToolsGrouped, Expanded: map[int]bool{}, Terms: []string{"needle"}}
	got := lineTexts(BuildLines(groupedFixture(), session.Claude, d, 80))
	if !strings.Contains(got, "| needle in output") {
		t.Errorf("a match inside a call should open its group and the call:\n%s", got)
	}
	if strings.Contains(got, "| x") {
		t.Errorf("calls without a match should stay folded:\n%s", got)
	}
}

func TestPromptsHaveNoGutter(t *testing.T) {
	msgs := []session.Message{{Kind: session.KindUser, Text: "hello there"}}
	for _, l := range BuildLines(msgs, session.Claude, Display{}, 80) {
		if strings.HasPrefix(l.Text, "|") {
			t.Errorf("prompt line has a gutter: %q", l.Text)
		}
	}
}

func TestEachImageIsItsOwnClickTarget(t *testing.T) {
	img := session.Image{MediaType: "image/png", Data: make([]byte, 2048)}
	msgs := []session.Message{{Kind: session.KindUser, Text: "two shots", Images: []session.Image{img, img, {MediaType: "image/png"}}}}
	var args []int
	for _, l := range BuildLines(msgs, session.Claude, Display{}, 80) {
		if l.Fold == FoldImage {
			args = append(args, l.Arg)
		}
	}
	if len(args) != 2 || args[0] != 0 || args[1] != 1 {
		t.Errorf("image targets = %v, want [0 1] (an image that was not stored has nothing to open)", args)
	}
}
