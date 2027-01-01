package session

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"syscall"
	"time"
)

// ID is the identifier the agent itself uses for the session, the one its
// resume command takes: the UUID in the file name for all three agents.
func (i Info) ID() string {
	base := strings.TrimSuffix(filepath.Base(i.Path), i.Source.ext())
	switch i.Source {
	case Codex:
		// rollout-<timestamp>-<uuid>
		if len(base) > 36 {
			return base[len(base)-36:]
		}
	case Pi:
		// <timestamp>_<uuid>
		if k := strings.LastIndexByte(base, '_'); k >= 0 {
			return base[k+1:]
		}
	}
	return base
}

// Activity is whether a session is in use right now.
type Activity int

const (
	Closed Activity = iota
	// Recent means the log was written a moment ago. It is all that can be
	// said about agents that do not register their running instances.
	Recent
	// Idle is a running agent waiting for the person.
	Idle
	// Busy is a running agent working on a turn.
	Busy
)

// recentWindow is how long after its last write a session counts as Recent.
const recentWindow = 2 * time.Minute

func (a Activity) String() string {
	switch a {
	case Recent:
		return "recent"
	case Idle:
		return "idle"
	case Busy:
		return "busy"
	}
	return "closed"
}

// Open is whether the session appears to be running.
func (a Activity) Open() bool { return a != Closed }

// Live maps session IDs to the state a running agent reported.
type Live map[string]Activity

// LiveSessions reads the registry Claude Code keeps, one file per running
// instance named after its process. Files left behind by a process that has
// died are ignored.
func LiveSessions(home string) Live {
	dir := filepath.Join(home, ".claude")
	if d := os.Getenv("CLAUDE_CONFIG_DIR"); d != "" {
		dir = d
	}
	live := Live{}
	files, _ := filepath.Glob(filepath.Join(dir, "sessions", "*.json"))
	for _, f := range files {
		raw, err := os.ReadFile(f)
		if err != nil {
			continue
		}
		var rec struct {
			PID       int    `json:"pid"`
			SessionID string `json:"sessionId"`
			Status    string `json:"status"`
		}
		if json.Unmarshal(raw, &rec) != nil || rec.SessionID == "" || !alive(rec.PID) {
			continue
		}
		if rec.Status == "busy" {
			live[rec.SessionID] = Busy
		} else {
			live[rec.SessionID] = Idle
		}
	}
	return live
}

func alive(pid int) bool {
	if pid <= 0 {
		return false
	}
	err := syscall.Kill(pid, 0)
	return err == nil || err == syscall.EPERM
}

// Activity says whether the session is open, from the registry for Claude
// and from how recently the log was written otherwise.
func (l Live) Activity(i Info, now time.Time) Activity {
	if a, ok := l[i.ID()]; ok && i.Source == Claude {
		return a
	}
	if now.Sub(i.Modified) < recentWindow {
		return Recent
	}
	return Closed
}
