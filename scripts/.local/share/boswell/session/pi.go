package session

import (
	"encoding/json"
	"io"
	"os"
	"strings"
)

type piRecord struct {
	Type      string `json:"type"`
	ID        string `json:"id"`
	ParentID  string `json:"parentId"`
	Timestamp string `json:"timestamp"`
	CWD       string `json:"cwd"`
	Message   struct {
		Role     string          `json:"role"`
		Content  json.RawMessage `json:"content"`
		ToolName string          `json:"toolName"`
		CallID   string          `json:"toolCallId"`
		IsError  bool            `json:"isError"`
	} `json:"message"`
}

type piBlock struct {
	Type      string          `json:"type"`
	Text      string          `json:"text"`
	Thinking  string          `json:"thinking"`
	ID        string          `json:"id"`
	Name      string          `json:"name"`
	Arguments json.RawMessage `json:"arguments"`
}

// parsePi follows the active branch only. pi sessions are a tree (every
// entry names its parent, and editing an earlier prompt forks it), so file
// order would interleave abandoned branches; the active one is the path
// from the last entry back to the root.
func parsePi(r io.Reader) ([]Message, error) {
	var recs []piRecord
	err := eachLine(r, func(line []byte) bool {
		var rec piRecord
		if json.Unmarshal(line, &rec) == nil {
			recs = append(recs, rec)
		}
		return true
	})
	if err != nil {
		return nil, err
	}
	byID := make(map[string]int, len(recs))
	last := -1
	for i, rec := range recs {
		if rec.ID != "" {
			byID[rec.ID] = i
			last = i
		}
	}
	var path []int
	seen := map[int]bool{}
	for i := last; i >= 0 && !seen[i]; {
		seen[i] = true
		path = append(path, i)
		next, ok := byID[recs[i].ParentID]
		if !ok {
			break
		}
		i = next
	}

	var msgs []Message
	for k := len(path) - 1; k >= 0; k-- {
		rec := recs[path[k]]
		if rec.Type != "message" {
			continue
		}
		t := parseTime(rec.Timestamp)
		m := rec.Message
		switch m.Role {
		case "user":
			msgs = append(msgs, Message{Kind: KindUser, Time: t, Text: textOf(m.Content)})
		case "toolResult":
			msgs = append(msgs, Message{Kind: KindToolResult, Time: t, Name: m.ToolName, CallID: m.CallID, Text: textOf(m.Content), IsError: m.IsError})
		case "assistant":
			var blocks []piBlock
			if json.Unmarshal(m.Content, &blocks) != nil {
				msgs = append(msgs, Message{Kind: KindAssistant, Time: t, Text: textOf(m.Content)})
				continue
			}
			for _, b := range blocks {
				switch b.Type {
				case "text":
					msgs = append(msgs, Message{Kind: KindAssistant, Time: t, Text: b.Text})
				case "thinking":
					if strings.TrimSpace(b.Thinking) != "" {
						msgs = append(msgs, Message{Kind: KindThinking, Time: t, Text: b.Thinking})
					}
				case "toolCall":
					summary, text := summarizeInput(b.Arguments)
					msgs = append(msgs, Message{Kind: KindToolCall, Time: t, Name: b.Name, CallID: b.ID, Summary: summary, Text: text})
				}
			}
		case "system":
			// The system prompt is the same few kilobytes in every session.
		default:
			msgs = append(msgs, Message{Kind: KindMeta, Time: t, Name: m.Role, Text: textOf(m.Content)})
		}
	}
	return msgs, nil
}

func indexPi(path string, info *Info) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()
	return eachLine(io.LimitReader(f, 8<<20), func(line []byte) bool {
		var rec piRecord
		if json.Unmarshal(line, &rec) != nil {
			return true
		}
		if rec.Type == "session" {
			info.CWD = rec.CWD
			info.Started = parseTime(rec.Timestamp)
		}
		if rec.Type == "message" && rec.Message.Role == "user" {
			info.Title = titleFrom(textOf(rec.Message.Content))
			return false
		}
		return true
	})
}
