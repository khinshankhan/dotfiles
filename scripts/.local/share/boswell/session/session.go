// Package session finds Claude Code, Codex, pi and Antigravity sessions on disk and
// reads them into one shared message shape.
package session

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"sort"
	"strings"
	"time"
)

// Source names the agent that wrote a session.
type Source string

const (
	Claude Source = "claude"
	Codex  Source = "codex"
	Pi     Source = "pi"
	Agy    Source = "agy"
)

// Kind is what a message is, which decides how it is shown.
type Kind int

const (
	KindUser Kind = iota
	KindAssistant
	KindThinking
	KindToolCall
	KindToolResult
	// KindMeta is text the harness injected rather than the person typed:
	// environment context, AGENTS.md, compaction summaries, system notes.
	KindMeta
)

// Message is one block of a session, flattened from whatever shape the
// source used.
type Message struct {
	Kind Kind
	Time time.Time
	// Name is the tool name for tool calls and results, empty otherwise.
	Name string
	// CallID ties a tool result to the call that produced it. Agents that
	// run tools in parallel write all the calls and then all the results,
	// so position alone cannot pair them. Empty when the source has none.
	CallID string
	// Summary is a one-line form of a tool call (the command, the path).
	Summary string
	Text    string
	IsError bool
	// Images are pictures attached to the message. The terminal cannot show
	// them inline, but the viewer can open them in the system viewer.
	Images []Image
}

// Image is a decoded attachment.
type Image struct {
	MediaType string
	Data      []byte
}

// Info is what the session list needs, read without parsing the whole file.
type Info struct {
	Source   Source
	Path     string
	CWD      string
	Title    string
	Started  time.Time
	Modified time.Time
	Size     int64

	// skip marks a session with nothing worth listing.
	skip bool
}

// Load reads every message of a session.
func Load(info Info) ([]Message, error) {
	if info.Source == Agy {
		return parseAgy(info.Path)
	}
	f, err := os.Open(info.Path)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	switch info.Source {
	case Claude:
		return parseClaude(f)
	case Codex:
		return parseCodex(f)
	case Pi:
		return parsePi(f)
	}
	return nil, fmt.Errorf("unknown source %q", info.Source)
}

// eachLine calls fn for every non-empty line. Lines in these logs can be
// many megabytes, so this avoids bufio.Scanner's token limit.
func eachLine(r io.Reader, fn func(line []byte) bool) error {
	br := bufio.NewReaderSize(r, 256*1024)
	for {
		line, err := br.ReadBytes('\n')
		line = bytes.TrimSpace(line)
		if len(line) > 0 && !fn(line) {
			return nil
		}
		if errors.Is(err, io.EOF) {
			return nil
		}
		if err != nil {
			return err
		}
	}
}

func parseTime(s string) time.Time {
	t, err := time.Parse(time.RFC3339Nano, s)
	if err != nil {
		return time.Time{}
	}
	return t
}

// textOf flattens the content shapes all three sources use: a bare string,
// or a list of blocks that carry text in "text" (images become a marker).
func textOf(raw json.RawMessage) string {
	if len(raw) == 0 {
		return ""
	}
	var s string
	if json.Unmarshal(raw, &s) == nil {
		return s
	}
	var blocks []struct {
		Type string `json:"type"`
		Text string `json:"text"`
	}
	if json.Unmarshal(raw, &blocks) != nil {
		return string(raw)
	}
	parts := make([]string, 0, len(blocks))
	for _, b := range blocks {
		switch {
		case b.Text != "":
			parts = append(parts, b.Text)
		case strings.Contains(b.Type, "image"):
			parts = append(parts, "[image]")
		}
	}
	return strings.Join(parts, "\n")
}

// summarizeInput turns tool arguments into a one-line summary and a full
// text. A tool with one obvious field (a command, a path) shows just that;
// anything else shows indented JSON.
func summarizeInput(input json.RawMessage) (summary string, text string) {
	var fields map[string]any
	if json.Unmarshal(input, &fields) != nil {
		var s string
		if json.Unmarshal(input, &s) == nil {
			return firstLine(s), s
		}
		return firstLine(string(input)), string(input)
	}
	for _, key := range []string{"command", "cmd", "file_path", "path", "pattern", "url", "query", "description", "prompt"} {
		v, ok := fields[key]
		if !ok {
			continue
		}
		var s string
		switch t := v.(type) {
		case string:
			s = t
		case []any:
			// Codex shell calls pass argv, eg ["bash", "-lc", "ls"].
			words := make([]string, 0, len(t))
			for _, w := range t {
				words = append(words, fmt.Sprint(w))
			}
			s = strings.Join(words, " ")
		default:
			continue
		}
		summary = s
		break
	}
	pretty, err := marshalPlain(fields, "  ")
	if err != nil {
		pretty = input
	}
	if summary == "" {
		compact, _ := marshalPlain(fields, "")
		summary = string(compact)
	}
	if len(fields) == 1 || (len(fields) <= 3 && (fields["command"] != nil || fields["cmd"] != nil)) {
		return firstLine(summary), summary
	}
	return firstLine(summary), string(pretty)
}

func firstLine(s string) string {
	s = strings.TrimSpace(s)
	if i := strings.IndexByte(s, '\n'); i >= 0 {
		return s[:i] + " ..."
	}
	return s
}

// titleFrom picks a list title out of a first prompt.
func titleFrom(s string) string {
	s = strings.Join(strings.Fields(s), " ")
	if len(s) > 200 {
		s = s[:200]
	}
	return s
}

// SortByModified puts the most recently touched sessions first.
func SortByModified(infos []Info) {
	sort.Slice(infos, func(i, j int) bool { return infos[i].Modified.After(infos[j].Modified) })
}

// marshalPlain is json.MarshalIndent without escaping <, > and &, so code in
// tool input reads as written instead of as \u003c.
func marshalPlain(v any, indent string) ([]byte, error) {
	var b bytes.Buffer
	enc := json.NewEncoder(&b)
	enc.SetEscapeHTML(false)
	enc.SetIndent("", indent)
	if err := enc.Encode(v); err != nil {
		return nil, err
	}
	return bytes.TrimRight(b.Bytes(), "\n"), nil
}
