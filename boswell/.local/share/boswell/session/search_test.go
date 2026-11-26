package session

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
)

const claudeFixture = `{"type":"user","timestamp":"2026-01-01T00:00:00Z","cwd":"/work","message":{"role":"user","content":"please fix the Flux Capacitor"}}
{"type":"assistant","timestamp":"2026-01-01T00:00:01Z","message":{"role":"assistant","content":[{"type":"text","text":"Reading the capacitor now"}]}}
{"type":"queue-operation","note":"secretword only in bookkeeping"}
`

func writeSession(t *testing.T, dir, name, body string) Info {
	t.Helper()
	path := filepath.Join(dir, name)
	if err := os.WriteFile(path, []byte(body), 0o600); err != nil {
		t.Fatal(err)
	}
	return Info{Source: Claude, Path: path}
}

func TestSearchMatchesAcrossCaseAndTerms(t *testing.T) {
	dir := t.TempDir()
	infos := []Info{
		writeSession(t, dir, "a.jsonl", claudeFixture),
		writeSession(t, dir, "b.jsonl", `{"type":"user","message":{"role":"user","content":"unrelated"}}`+"\n"),
	}
	hits := Search(infos, "flux CAPACITOR")
	if len(hits) != 1 || hits[0].Info.Path != infos[0].Path {
		t.Fatalf("hits = %+v", hits)
	}
	if hits[0].Message != 0 || !strings.Contains(hits[0].Snippet, "Flux Capacitor") {
		t.Errorf("hit = %+v", hits[0])
	}
}

func TestSearchIgnoresBookkeepingLines(t *testing.T) {
	infos := []Info{writeSession(t, t.TempDir(), "a.jsonl", claudeFixture)}
	if hits := Search(infos, "secretword"); len(hits) != 0 {
		t.Errorf("matched bookkeeping: %+v", hits)
	}
}

func TestSearchNeedsEveryTerm(t *testing.T) {
	infos := []Info{writeSession(t, t.TempDir(), "a.jsonl", claudeFixture)}
	if hits := Search(infos, "capacitor banana"); len(hits) != 0 {
		t.Errorf("matched with a missing term: %+v", hits)
	}
}

func TestFileContainsAllAcrossChunkBoundary(t *testing.T) {
	path := filepath.Join(t.TempDir(), "big.jsonl")
	body := strings.Repeat("x", 1<<20-3) + "NEEDLE" + strings.Repeat("y", 100)
	if err := os.WriteFile(path, []byte(body), 0o600); err != nil {
		t.Fatal(err)
	}
	ok, _ := fileContainsAll(path, []string{"needle"}, nil)
	if !ok {
		t.Error("term split by the chunk boundary was missed")
	}
}
