package main

import (
	"bytes"
	"encoding/json"
	"strings"
	"testing"
	"time"

	"github.com/khinshankhan/boswell/session"
)

func TestSessionJSONCarriesIDStateAndResume(t *testing.T) {
	now := time.Now()
	in := session.Info{Source: session.Claude, Path: "/p/abc-123.jsonl", CWD: "/work", Title: "fix it", Modified: now.Add(-time.Hour), Started: now.Add(-2 * time.Hour)}
	got := toSessionJSON(in, session.Live{"abc-123": session.Busy}, now)
	if got.ID != "abc-123" || got.Agent != "claude" || got.State != "busy" || !got.Open {
		t.Errorf("session = %+v", got)
	}
	if got.Resume != "cd /work && claude --resume abc-123" {
		t.Errorf("resume = %q", got.Resume)
	}
	closed := toSessionJSON(in, nil, now)
	if closed.State != "closed" || closed.Open {
		t.Errorf("a session nobody runs should be closed: %+v", closed)
	}
}

func TestEmptyListIsAnEmptyArray(t *testing.T) {
	var b bytes.Buffer
	if err := writeJSON(&b, make([]sessionJSON, 0)); err != nil {
		t.Fatal(err)
	}
	if strings.TrimSpace(b.String()) != "[]" {
		t.Errorf("got %q, want []", b.String())
	}
}

func TestMessagesJSONNamesKindsAndSizesImages(t *testing.T) {
	msgs := []session.Message{
		{Kind: session.KindUser, Text: "look <b>", Images: []session.Image{{MediaType: "image/png", Data: make([]byte, 10)}}},
		{Kind: session.KindToolCall, Name: "Bash", CallID: "1", Summary: "ls"},
		{Kind: session.KindToolResult, CallID: "1", Text: "boom", IsError: true},
	}
	var b bytes.Buffer
	if err := writeJSON(&b, toMessagesJSON(msgs)); err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(b.String(), "look <b>") {
		t.Errorf("markup in text should not be escaped: %s", b.String())
	}
	var got []messageJSON
	if err := json.Unmarshal(b.Bytes(), &got); err != nil {
		t.Fatal(err)
	}
	kinds := []string{got[0].Kind, got[1].Kind, got[2].Kind}
	if strings.Join(kinds, ",") != "user,tool_call,tool_result" {
		t.Errorf("kinds = %v", kinds)
	}
	if got[0].Images[0].Bytes != 10 || got[0].Images[0].MediaType != "image/png" {
		t.Errorf("image = %+v", got[0].Images)
	}
	if !got[2].IsError || got[1].CallID != "1" {
		t.Errorf("tool fields lost: %+v", got)
	}
}
