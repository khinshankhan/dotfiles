package main

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/khinshankhan/boswell/session"
)

func TestResolveSessionByIDPrefixAndPath(t *testing.T) {
	dir := t.TempDir()
	file := filepath.Join(dir, "x.jsonl")
	os.WriteFile(file, []byte("{}\n"), 0o644)
	infos := []session.Info{
		{Source: session.Claude, Path: "/p/aaaa1111-0000.jsonl", Title: "one"},
		{Source: session.Claude, Path: "/p/aaaa2222-0000.jsonl", Title: "two"},
		{Source: session.Claude, Path: "/p/bbbb3333-0000.jsonl", Title: "three"},
	}
	if in, err := resolveSession(infos, "bbbb", "/h"); err != nil || in.Title != "three" {
		t.Errorf("unique prefix: %+v, %v", in, err)
	}
	if in, err := resolveSession(infos, "AAAA2222-0000", "/h"); err != nil || in.Title != "two" {
		t.Errorf("full id, any case: %+v, %v", in, err)
	}
	if _, err := resolveSession(infos, "aaaa", "/h"); err == nil || !strings.Contains(err.Error(), "matches 2 sessions") {
		t.Errorf("ambiguous prefix should list the matches: %v", err)
	}
	if _, err := resolveSession(infos, "bb", "/h"); err == nil || !strings.Contains(err.Error(), "at least") {
		t.Errorf("short prefix should be refused: %v", err)
	}
	if _, err := resolveSession(infos, "nothing-here", "/h"); err == nil {
		t.Error("an unknown id should fail")
	}
	if in, err := resolveSession(nil, file, "/h"); err != nil || in.Path != file {
		t.Errorf("a path to a file needs no index: %+v, %v", in, err)
	}
}
