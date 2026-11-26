package session

import (
	"encoding/json"
	"io"
	"os"
	"strings"
)

type codexRecord struct {
	Timestamp string `json:"timestamp"`
	Type      string `json:"type"`
	Payload   struct {
		Type      string          `json:"type"`
		Role      string          `json:"role"`
		Content   json.RawMessage `json:"content"`
		Name      string          `json:"name"`
		Arguments json.RawMessage `json:"arguments"`
		Input     json.RawMessage `json:"input"`
		Output    json.RawMessage `json:"output"`
		CallID    string          `json:"call_id"`
		Summary   json.RawMessage `json:"summary"`
		CWD       string          `json:"cwd"`
		Timestamp string          `json:"timestamp"`
	} `json:"payload"`
}

// codexInjected reports whether a "user" message is context Codex added
// rather than something the person typed.
func codexInjected(text string) bool {
	t := strings.TrimSpace(text)
	for _, prefix := range []string{"<environment_context>", "# AGENTS.md instructions", "<user_instructions>", "<turn_aborted>", "<permissions instructions>"} {
		if strings.HasPrefix(t, prefix) {
			return true
		}
	}
	return false
}

func parseCodex(r io.Reader) ([]Message, error) {
	var msgs []Message
	toolNames := map[string]string{}
	err := eachLine(r, func(line []byte) bool {
		var rec codexRecord
		if json.Unmarshal(line, &rec) != nil || rec.Type != "response_item" {
			return true
		}
		p := rec.Payload
		t := parseTime(rec.Timestamp)
		switch p.Type {
		case "message":
			text := textOf(p.Content)
			switch {
			case p.Role == "assistant":
				msgs = append(msgs, Message{Kind: KindAssistant, Time: t, Text: text})
			case p.Role == "user" && !codexInjected(text):
				msgs = append(msgs, Message{Kind: KindUser, Time: t, Text: text})
			default:
				msgs = append(msgs, Message{Kind: KindMeta, Time: t, Name: p.Role, Text: text})
			}
		case "reasoning":
			if text := textOf(p.Summary); strings.TrimSpace(text) != "" {
				msgs = append(msgs, Message{Kind: KindThinking, Time: t, Text: text})
			}
		case "function_call":
			toolNames[p.CallID] = p.Name
			// arguments is a JSON object encoded as a string.
			var args string
			raw := p.Arguments
			if json.Unmarshal(p.Arguments, &args) == nil {
				raw = json.RawMessage(args)
			}
			summary, text := summarizeInput(raw)
			msgs = append(msgs, Message{Kind: KindToolCall, Time: t, Name: p.Name, CallID: p.CallID, Summary: summary, Text: text})
		case "custom_tool_call":
			toolNames[p.CallID] = p.Name
			summary, text := summarizeInput(p.Input)
			msgs = append(msgs, Message{Kind: KindToolCall, Time: t, Name: p.Name, CallID: p.CallID, Summary: summary, Text: text})
		case "function_call_output", "custom_tool_call_output":
			msgs = append(msgs, Message{Kind: KindToolResult, Time: t, Name: toolNames[p.CallID], CallID: p.CallID, Text: codexOutput(p.Output)})
		}
		return true
	})
	return msgs, err
}

// codexOutput handles the three output shapes seen: a string, a list of
// input_text blocks, and an object with an "output" or "content" field.
func codexOutput(raw json.RawMessage) string {
	var obj struct {
		Output  *string         `json:"output"`
		Content json.RawMessage `json:"content"`
	}
	if json.Unmarshal(raw, &obj) == nil {
		if obj.Output != nil {
			return *obj.Output
		}
		if len(obj.Content) > 0 {
			return textOf(obj.Content)
		}
	}
	return textOf(raw)
}

func indexCodex(path string, info *Info) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()
	return eachLine(io.LimitReader(f, 8<<20), func(line []byte) bool {
		var rec codexRecord
		if json.Unmarshal(line, &rec) != nil {
			return true
		}
		p := rec.Payload
		if rec.Type == "session_meta" {
			info.CWD = p.CWD
			info.Started = parseTime(p.Timestamp)
			if info.Started.IsZero() {
				info.Started = parseTime(rec.Timestamp)
			}
			return true
		}
		if rec.Type == "response_item" && p.Type == "message" && p.Role == "user" {
			if text := textOf(p.Content); !codexInjected(text) && !strings.HasPrefix(strings.TrimSpace(text), "<image") {
				info.Title = titleFrom(text)
				return false
			}
		}
		return true
	})
}
