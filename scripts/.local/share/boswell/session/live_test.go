package session

import (
	"os"
	"path/filepath"
	"strconv"
	"testing"
	"time"
)

func TestID(t *testing.T) {
	cases := []struct {
		in   Info
		want string
	}{
		{Info{Source: Claude, Path: "/p/abc-123.jsonl"}, "abc-123"},
		{Info{Source: Codex, Path: "/p/rollout-2026-01-02T03-04-05-0198aaaa-bbbb-cccc-dddd-eeeeffff0000.jsonl"}, "0198aaaa-bbbb-cccc-dddd-eeeeffff0000"},
		{Info{Source: Pi, Path: "/p/2026-01-02T03-04-05-000Z_0198aaaa-bbbb-cccc-dddd-eeeeffff0000.jsonl"}, "0198aaaa-bbbb-cccc-dddd-eeeeffff0000"},
	}
	for _, c := range cases {
		if got := c.in.ID(); got != c.want {
			t.Errorf("ID(%s) = %q, want %q", c.in.Path, got, c.want)
		}
	}
}

func TestLiveSessions(t *testing.T) {
	home := t.TempDir()
	dir := filepath.Join(home, ".claude", "sessions")
	os.MkdirAll(dir, 0o755)
	me := strconv.Itoa(os.Getpid())
	os.WriteFile(filepath.Join(dir, "1.json"), []byte(`{"pid":`+me+`,"sessionId":"running","status":"busy"}`), 0o644)
	os.WriteFile(filepath.Join(dir, "2.json"), []byte(`{"pid":`+me+`,"sessionId":"waiting","status":"idle"}`), 0o644)
	os.WriteFile(filepath.Join(dir, "3.json"), []byte(`{"pid":2147483000,"sessionId":"dead","status":"busy"}`), 0o644)

	live := LiveSessions(home)
	now := time.Now()
	old := now.Add(-time.Hour)
	if got := live.Activity(Info{Source: Claude, Path: "running.jsonl", Modified: old}, now); got != Busy {
		t.Errorf("running = %v, want Busy", got)
	}
	if got := live.Activity(Info{Source: Claude, Path: "waiting.jsonl", Modified: old}, now); got != Idle {
		t.Errorf("waiting = %v, want Idle", got)
	}
	if got := live.Activity(Info{Source: Claude, Path: "dead.jsonl", Modified: old}, now); got != Closed {
		t.Errorf("dead process = %v, want Closed", got)
	}
	if got := live.Activity(Info{Source: Pi, Path: "x_y.jsonl", Modified: now.Add(-10 * time.Second)}, now); got != Recent {
		t.Errorf("just written pi = %v, want Recent", got)
	}
}

func TestActivityNames(t *testing.T) {
	for a, want := range map[Activity]string{Closed: "closed", Recent: "recent", Idle: "idle", Busy: "busy"} {
		if a.String() != want {
			t.Errorf("%d = %q, want %q", a, a.String(), want)
		}
	}
}
