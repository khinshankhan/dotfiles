package session

import (
	"testing"
)

func TestResumeCommand(t *testing.T) {
	tests := []struct {
		name string
		info Info
		want string
	}{
		{
			"claude",
			Info{Source: Claude, CWD: "/work/app", Path: "/h/.claude/projects/p/abc-123.jsonl"},
			"cd /work/app && claude --resume abc-123",
		},
		{
			"codex takes the trailing uuid",
			Info{Source: Codex, CWD: "/work", Path: "/h/.codex/sessions/2026/09/29/rollout-2026-09-29T01-25-28-01a0eba0-072d-7b83-b407-5449737556d3.jsonl"},
			"cd /work && codex resume 01a0eba0-072d-7b83-b407-5449737556d3",
		},
		{
			"pi uses the file",
			Info{Source: Pi, CWD: "/work", Path: "/h/.pi/agent/sessions/x/2026_abc.jsonl"},
			"cd /work && pi --session /h/.pi/agent/sessions/x/2026_abc.jsonl",
		},
		{
			"quotes spaces and apostrophes",
			Info{Source: Claude, CWD: "/my work/it's", Path: "/p/abc.jsonl"},
			`cd '/my work/it'\''s' && claude --resume abc`,
		},
		{
			"no cwd",
			Info{Source: Claude, Path: "/p/abc.jsonl"},
			"claude --resume abc",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := tt.info.ResumeCommand(); got != tt.want {
				t.Errorf("got  %s\nwant %s", got, tt.want)
			}
		})
	}
}
