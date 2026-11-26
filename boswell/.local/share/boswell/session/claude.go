package session

import (
	"bytes"
	"encoding/base64"
	"encoding/json"
	"io"
	"os"
	"strings"
)

type claudeRecord struct {
	Type             string `json:"type"`
	Timestamp        string `json:"timestamp"`
	CWD              string `json:"cwd"`
	IsMeta           bool   `json:"isMeta"`
	IsCompactSummary bool   `json:"isCompactSummary"`
	AITitle          string `json:"aiTitle"`
	Message          struct {
		Role    string          `json:"role"`
		Content json.RawMessage `json:"content"`
	} `json:"message"`
}

type claudeBlock struct {
	Type      string          `json:"type"`
	Text      string          `json:"text"`
	Thinking  string          `json:"thinking"`
	Name      string          `json:"name"`
	ID        string          `json:"id"`
	Input     json.RawMessage `json:"input"`
	ToolUseID string          `json:"tool_use_id"`
	Content   json.RawMessage `json:"content"`
	IsError   bool            `json:"is_error"`
	Source    struct {
		Type      string `json:"type"`
		MediaType string `json:"media_type"`
		Data      string `json:"data"`
	} `json:"source"`
}

func parseClaude(r io.Reader) ([]Message, error) {
	var msgs []Message
	toolNames := map[string]string{}
	err := eachLine(r, func(line []byte) bool {
		// Most lines are bookkeeping (api requests, snapshots, modes); skip
		// them before paying for a decode.
		if !bytes.Contains(line, []byte(`"type":"user"`)) && !bytes.Contains(line, []byte(`"type":"assistant"`)) {
			return true
		}
		var rec claudeRecord
		if json.Unmarshal(line, &rec) != nil {
			return true
		}
		if rec.Type != "user" && rec.Type != "assistant" {
			return true
		}
		t := parseTime(rec.Timestamp)
		var s string
		if json.Unmarshal(rec.Message.Content, &s) == nil {
			kind := KindUser
			if rec.Type == "assistant" {
				kind = KindAssistant
			}
			if rec.IsMeta || rec.IsCompactSummary {
				kind = KindMeta
			}
			msgs = append(msgs, Message{Kind: kind, Time: t, Text: s})
			return true
		}
		var blocks []claudeBlock
		if json.Unmarshal(rec.Message.Content, &blocks) != nil {
			return true
		}
		recStart := len(msgs)
		// A prompt with a pasted image arrives as several blocks; they are
		// one message to the reader.
		lastUser := func() *Message {
			if len(msgs) > recStart && msgs[len(msgs)-1].Kind == KindUser {
				return &msgs[len(msgs)-1]
			}
			return nil
		}
		for _, b := range blocks {
			switch b.Type {
			case "text":
				kind := KindAssistant
				if rec.Type == "user" {
					kind = KindUser
					if rec.IsMeta {
						kind = KindMeta
					}
				}
				if m := lastUser(); m != nil && kind == KindUser {
					m.Text = strings.TrimRight(m.Text+"\n"+b.Text, "\n")
					continue
				}
				msgs = append(msgs, Message{Kind: kind, Time: t, Text: b.Text})
			case "thinking":
				if strings.TrimSpace(b.Thinking) != "" {
					msgs = append(msgs, Message{Kind: KindThinking, Time: t, Text: b.Thinking})
				}
			case "tool_use":
				toolNames[b.ID] = b.Name
				summary, text := summarizeInput(b.Input)
				msgs = append(msgs, Message{Kind: KindToolCall, Time: t, Name: b.Name, CallID: b.ID, Summary: summary, Text: text})
			case "tool_result":
				msgs = append(msgs, Message{Kind: KindToolResult, Time: t, Name: toolNames[b.ToolUseID], CallID: b.ToolUseID, Text: textOf(b.Content), IsError: b.IsError})
			case "image":
				img := Image{MediaType: b.Source.MediaType}
				if b.Source.Type == "base64" {
					img.Data, _ = base64.StdEncoding.DecodeString(b.Source.Data)
				}
				if m := lastUser(); m != nil {
					m.Images = append(m.Images, img)
				} else {
					msgs = append(msgs, Message{Kind: KindUser, Time: t, Images: []Image{img}})
				}
			}
		}
		return true
	})
	return msgs, err
}

// indexClaude reads the head of the file for cwd, start time and first
// prompt, and the tail for the latest ai-title, which Claude Code rewrites
// as the session goes on.
func indexClaude(path string, info *Info) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()

	var headTitle, firstPrompt string
	head := io.LimitReader(f, 4<<20)
	err = eachLine(head, func(line []byte) bool {
		isUser := bytes.Contains(line, []byte(`"type":"user"`))
		isTitle := bytes.Contains(line, []byte(`"type":"ai-title"`))
		if !isUser && !isTitle && info.CWD != "" {
			return true
		}
		var rec claudeRecord
		if json.Unmarshal(line, &rec) != nil {
			return true
		}
		if info.CWD == "" && rec.CWD != "" {
			info.CWD = rec.CWD
		}
		if info.Started.IsZero() && rec.Timestamp != "" {
			info.Started = parseTime(rec.Timestamp)
		}
		if rec.Type == "ai-title" && rec.AITitle != "" {
			headTitle = rec.AITitle
		}
		if rec.Type == "user" && firstPrompt == "" && !rec.IsMeta && !rec.IsCompactSummary {
			var s string
			if json.Unmarshal(rec.Message.Content, &s) == nil && !strings.HasPrefix(strings.TrimSpace(s), "<") {
				firstPrompt = s
			}
		}
		return firstPrompt == "" || headTitle == ""
	})
	if err != nil {
		return err
	}

	tailTitle := ""
	const tail = 512 << 10
	if info.Size > tail {
		if _, err := f.Seek(-tail, io.SeekEnd); err == nil {
			_ = eachLine(f, func(line []byte) bool {
				if bytes.Contains(line, []byte(`"type":"ai-title"`)) {
					var rec claudeRecord
					if json.Unmarshal(line, &rec) == nil && rec.AITitle != "" {
						tailTitle = rec.AITitle
					}
				}
				return true
			})
		}
	}
	switch {
	case tailTitle != "":
		info.Title = tailTitle
	case headTitle != "":
		info.Title = headTitle
	default:
		info.Title = titleFrom(firstPrompt)
	}
	return nil
}
