package main

import (
	"encoding/json"
	"io"
	"time"

	"github.com/khinshankhan/boswell/session"
)

// sessionJSON is one session as a script sees it.
type sessionJSON struct {
	ID       string `json:"id"`
	Agent    string `json:"agent"`
	Path     string `json:"path"`
	CWD      string `json:"cwd"`
	Title    string `json:"title"`
	Started  string `json:"started,omitempty"`
	Modified string `json:"modified"`
	Size     int64  `json:"size"`
	// State is closed, recent, idle or busy; Open is true for the last
	// three. See session.Activity for how much each agent can tell.
	State  string `json:"state"`
	Open   bool   `json:"open"`
	Resume string `json:"resume"`

	// Search results only.
	Matches      *int   `json:"matches,omitempty"` // messages containing every word
	FirstMessage *int   `json:"first_message,omitempty"`
	Snippet      string `json:"snippet,omitempty"`
}

func toSessionJSON(in session.Info, live session.Live, now time.Time) sessionJSON {
	act := live.Activity(in, now)
	out := sessionJSON{
		ID:       in.ID(),
		Agent:    string(in.Source),
		Path:     in.Path,
		CWD:      in.CWD,
		Title:    in.Title,
		Modified: in.Modified.UTC().Format(time.RFC3339),
		Size:     in.Size,
		State:    act.String(),
		Open:     act.Open(),
		Resume:   in.ResumeCommand(),
	}
	if !in.Started.IsZero() {
		out.Started = in.Started.UTC().Format(time.RFC3339)
	}
	return out
}

func writeJSON(w io.Writer, v any) error {
	enc := json.NewEncoder(w)
	enc.SetEscapeHTML(false)
	enc.SetIndent("", "  ")
	return enc.Encode(v)
}

// messageJSON is one block of a transcript.
type messageJSON struct {
	Index   int         `json:"index"`
	Kind    string      `json:"kind"`
	Time    string      `json:"time,omitempty"`
	Name    string      `json:"name,omitempty"`
	CallID  string      `json:"call_id,omitempty"`
	Summary string      `json:"summary,omitempty"`
	Text    string      `json:"text"`
	IsError bool        `json:"is_error,omitempty"`
	Images  []imageJSON `json:"images,omitempty"`
}

// imageJSON describes an attachment without carrying its bytes.
type imageJSON struct {
	MediaType string `json:"media_type"`
	Bytes     int    `json:"bytes"`
}

func kindName(k session.Kind) string {
	switch k {
	case session.KindUser:
		return "user"
	case session.KindAssistant:
		return "assistant"
	case session.KindThinking:
		return "thinking"
	case session.KindToolCall:
		return "tool_call"
	case session.KindToolResult:
		return "tool_result"
	}
	return "meta"
}

func toMessagesJSON(msgs []session.Message) []messageJSON {
	out := make([]messageJSON, 0, len(msgs))
	for i, m := range msgs {
		mj := messageJSON{Index: i, Kind: kindName(m.Kind), Name: m.Name, CallID: m.CallID, Summary: m.Summary, Text: m.Text, IsError: m.IsError}
		if !m.Time.IsZero() {
			mj.Time = m.Time.UTC().Format(time.RFC3339)
		}
		for _, img := range m.Images {
			mj.Images = append(mj.Images, imageJSON{MediaType: img.MediaType, Bytes: len(img.Data)})
		}
		out = append(out, mj)
	}
	return out
}
