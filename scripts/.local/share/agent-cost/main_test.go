package main

import (
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"
)

// Expected dollars are worked out by hand from the pricing page.

const (
	you    = `"origin":{"kind":"human"},"promptSource":"typed",`
	wakeup = `"isMeta":true,"promptSource":"system",`
)

// callLine is a log line for one call; cache writes are the one hour kind.
func callLine(at, id string, read, write, output int) string {
	return fmt.Sprintf(`{"type":"assistant","timestamp":"2027-01-01T%sZ","cwd":"/work","message":{"id":%q,"model":"claude-opus-5-6","usage":`+
		`{"cache_read_input_tokens":%d,"cache_creation_input_tokens":%d,"cache_creation":{"ephemeral_1h_input_tokens":%d},"output_tokens":%d}}}`,
		at, id, read, write, write, output)
}

func userLine(at, extra, content string) string {
	return fmt.Sprintf(`{"type":"user","timestamp":"2027-01-01T%sZ",%s"message":{"content":%s}}`, at, extra, content)
}

// writeLogs makes a config folder holding these logs, by path under a project.
func writeLogs(t *testing.T, logs map[string][]string) {
	t.Helper()
	dir := t.TempDir()
	t.Setenv("CLAUDE_CONFIG_DIR", dir)
	for name, lines := range logs {
		path := filepath.Join(dir, "projects", "-work", name)
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(strings.Join(lines, "\n")), 0o644); err != nil {
			t.Fatal(err)
		}
	}
}

// output is what the command prints, a line each, with its spaces squeezed.
func output(t *testing.T, args ...string) []string {
	t.Helper()
	var out strings.Builder
	if err := execute(args, &out); err != nil {
		t.Fatal(err)
	}
	var lines []string
	for line := range strings.Lines(out.String()) {
		lines = append(lines, strings.Join(strings.Fields(line), " "))
	}
	return lines
}

func wantLine(t *testing.T, lines []string, want string) {
	t.Helper()
	if !slices.Contains(lines, want) {
		t.Errorf("missing line:\n  %s\ngot:\n  %s", want, strings.Join(lines, "\n  "))
	}
}

func TestPrices(t *testing.T) {
	for _, tt := range []struct{ name, model, usage, want string }{
		{"opus output", "claude-opus-5-6", `"output_tokens":1000000`, "Total $20.00"},
		{"opus read", "claude-opus-5-6", `"cache_read_input_tokens":1000000`, "Total $0.200"},
		{"5 minute write", "claude-opus-5-6", `"cache_creation_input_tokens":1000000`, "Total $5.00"},
		{"1 hour write", "claude-opus-5-6", `"cache_creation_input_tokens":1000000,"cache_creation":{"ephemeral_1h_input_tokens":1000000}`, "Total $8.00"},
		{"us only", "claude-sonnet-5-6", `"output_tokens":1000000,"inference_geo":"us"`, "Total $11.00"},
		{"fast mode", "claude-opus-5-5", `"output_tokens":1000000,"speed":"fast"`, "Total $40.00"},
		{"haiku short prompt", "claude-haiku-5-5", `"input_tokens":100000`, "Total $0.010"},
		{"haiku long prompt", "claude-haiku-5-5", `"input_tokens":200000`, "Total $0.100"},
		{"dated id", "claude-haiku-4-5-20251001", `"input_tokens":1000000`, "Total $1.00"},
		{"1m id", "claude-sonnet-5-6[1m]", `"input_tokens":1000000`, "Total $2.00"},
		{"unknown model", "claude-next-9", `"input_tokens":1000000`, "NOT COUNTED: 1 calls on claude-next-9, which has no price in agent-cost"},
	} {
		t.Run(tt.name, func(t *testing.T) {
			line := fmt.Sprintf(`{"type":"assistant","timestamp":"2027-01-01T01:00:00Z","message":{"id":"a","model":%q,"usage":{%s}}}`, tt.model, tt.usage)
			writeLogs(t, map[string][]string{"s.jsonl": {line}})
			wantLine(t, output(t, "s"), tt.want)
		})
	}
}

func TestSession(t *testing.T) {
	local := time.Local
	time.Local = time.UTC
	t.Cleanup(func() { time.Local = local })
	writeLogs(t, map[string][]string{
		"s.jsonl": {
			userLine("01:00:00", you, `"fix <b>it</b>"`),
			// one call, logged twice
			callLine("01:00:01", "a", 0, 50_000, 1),
			callLine("01:00:02.5", "a", 0, 50_000, 1000),
			userLine("01:00:03", "", `[{"type":"tool_result","content":"ok"}]`),
			userLine("01:00:04", `"isMeta":true,`, `"skill text"`),
			callLine("01:00:05", "b", 50_000, 1000, 0),
			`{"type":"assistant","cut off`,
			`{"type":"cost-state","startTime":1,"totalCostUSD":0.25}`,
			`{"type":"cost-state","startTime":1,"totalCostUSD":0.5}`,
			`{"type":"cost-state","startTime":2,"totalCostUSD":0.1}`,
			userLine("01:10:00", wakeup, `[{"type":"text","text":"check again"}]`),
			callLine("01:10:01", "c", 51_000, 500, 0),
		},
		// a fork, so it starts with a copy of call a
		"s/subagents/agent-1.jsonl": {
			callLine("01:00:01", "a", 0, 50_000, 1000),
			callLine("01:00:07", "d", 0, 10_000, 0),
		},
	})
	lines := output(t, "s", "--all")
	// 61k written at $8, 50k read at $0.20, 1000 out at $20
	wantLine(t, lines, "01-01 01:00 you 3 50k $0.518 94% 2% 4% fix it")
	// 500 written at $8, 51k read at $0.20
	wantLine(t, lines, "01-01 01:10 wakeup 1 52k $0.014 28% 72% 0% check again")
	// up to call b: 51k written, 50k read, 1000 out. its count restarted once
	wantLine(t, lines, "Claude Code's own count at 01-01 01:00 was $0.600, this one was $0.438. The gap is background calls the log leaves out.")
}

func TestRebuilt(t *testing.T) {
	first := []string{userLine("01:00:00", you, `"hi"`), callLine("01:00:01", "a", 0, 100_000, 0)}
	for _, tt := range []struct {
		name  string
		after []string
		want  string
	}{
		{"cache still warm", []string{callLine("01:30:00", "b", 100_000, 9000, 0)}, "s 1 2 $0.892 $0.892 100k 98% 2% 0% $0.00"},
		{"cache expired", []string{callLine("03:00:00", "b", 20_000, 85_000, 0)}, "s 1 2 $1.48 $1.48 100k 100% 0% 0% $0.640"},
		{"small miss", []string{callLine("01:30:00", "b", 96_000, 9000, 0)}, "s 1 2 $0.891 $0.891 100k 98% 2% 0% $0.00"},
		{"chat was summarized", []string{
			userLine("02:59:00", `"isCompactSummary":true,`, `"so far"`),
			callLine("03:00:00", "b", 20_000, 30_000, 0),
		}, "s 1 2 $1.04 $1.04 100k 100% 0% 0% $0.00"},
	} {
		t.Run(tt.name, func(t *testing.T) {
			writeLogs(t, map[string][]string{"s.jsonl": slices.Concat(first, tt.after)})
			wantLine(t, output(t, "s", "s"), tt.want)
		})
	}
}

func TestSeveralSessions(t *testing.T) {
	writeLogs(t, map[string][]string{
		"one.jsonl": {userLine("01:00:00", you, `"hi"`), callLine("01:00:01", "a", 0, 100_000, 0)},
		// forked from one, so it repeats call a
		"two.jsonl": {userLine("01:00:00", you, `"hi"`), callLine("01:00:01", "a", 0, 100_000, 0), callLine("01:00:02", "b", 100_000, 0, 10_000)},
	})
	// one is $0.80, two is $0.80 + $0.02 + $0.20
	wantLine(t, output(t, "one,two", "one"), "one,two 2 3 $1.82 $0.910 100k 88% 1% 11% $0.00")
	wantLine(t, output(t, "--days", "9999"), "/work 2 $1.02 78% 2% 20%")
}

func TestBadArguments(t *testing.T) {
	writeLogs(t, map[string][]string{
		"aa1.jsonl": {callLine("01:00:00", "a", 0, 1, 0)},
		"aa2.jsonl": {callLine("01:00:00", "b", 0, 1, 0)},
	})
	for _, args := range [][]string{{"nope"}, {"aa"}, {"aa1,"}, {"--days"}, {"--days", "x"}, {"--nope"}, {"--project", "elsewhere", "--days", "9999"}} {
		t.Run(strings.Join(args, " "), func(t *testing.T) {
			if err := execute(args, &strings.Builder{}); err == nil {
				t.Error("want an error")
			}
		})
	}
}
