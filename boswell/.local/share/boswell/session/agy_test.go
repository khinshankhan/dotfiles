package session

import (
	"database/sql"
	"os"
	"path/filepath"
	"testing"

	"google.golang.org/protobuf/encoding/protowire"
)

func pbBytes(num protowire.Number, b []byte) []byte {
	return protowire.AppendBytes(protowire.AppendTag(nil, num, protowire.BytesType), b)
}

func pbString(num protowire.Number, s string) []byte { return pbBytes(num, []byte(s)) }

func cat(parts ...[]byte) []byte {
	var out []byte
	for _, p := range parts {
		out = append(out, p...)
	}
	return out
}

// agyFixture writes a conversation the way Antigravity does: a prompt, a
// model turn with thinking, a reply and one tool call, and its result.
func agyFixture(t *testing.T) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), "2068a5eb-2a61-406a-810c-7663b60e980f.db")
	db, err := sql.Open("sqlite", path)
	if err != nil {
		t.Fatal(err)
	}
	defer db.Close()
	if _, err := db.Exec("CREATE TABLE steps (idx integer PRIMARY KEY, step_type integer NOT NULL DEFAULT 0, step_payload blob)"); err != nil {
		t.Fatal(err)
	}
	when := pbBytes(5, pbBytes(1, protowire.AppendVarint(protowire.AppendTag(nil, 1, protowire.VarintType), 1796670110)))
	call := pbBytes(7, cat(pbString(1, "call_1"), pbString(2, "run_command"), pbString(3, `{"CommandLine":"ls -la"}`)))
	result := cat(
		pbBytes(5, pbBytes(4, cat(pbString(1, "call_1"), pbString(2, "run_command")))),
		pbBytes(140, pbBytes(2, pbString(1, "Command exited with code 2.\nboom"))),
	)
	steps := [][]byte{
		cat(when, pbBytes(19, pbString(2, "list the files"))),
		cat(when, pbBytes(20, cat(pbString(3, "**Plan**\nlook around"), pbString(1, "On it."), call))),
		result,
	}
	types := []int{agyUser, agyModel, agyResult}
	for i, p := range steps {
		if _, err := db.Exec("INSERT INTO steps (idx, step_type, step_payload) VALUES (?, ?, ?)", i, types[i], p); err != nil {
			t.Fatal(err)
		}
	}
	return path
}

func TestParseAgy(t *testing.T) {
	msgs, err := parseAgy(agyFixture(t))
	if err != nil {
		t.Fatal(err)
	}
	want := []struct {
		kind Kind
		text string
	}{
		{KindUser, "list the files"},
		{KindThinking, "**Plan**\nlook around"},
		{KindAssistant, "On it."},
		{KindToolCall, `{"CommandLine":"ls -la"}`},
		{KindToolResult, "Command exited with code 2.\nboom"},
	}
	if len(msgs) != len(want) {
		t.Fatalf("got %d messages: %+v", len(msgs), msgs)
	}
	for i, w := range want {
		if msgs[i].Kind != w.kind || msgs[i].Text != w.text {
			t.Errorf("message %d = %v %q, want %v %q", i, msgs[i].Kind, msgs[i].Text, w.kind, w.text)
		}
	}
	if c := msgs[3]; c.Name != "run_command" || c.CallID != "call_1" || c.Summary != "ls -la" {
		t.Errorf("call = %+v", c)
	}
	if r := msgs[4]; r.CallID != "call_1" || !r.IsError {
		t.Errorf("result = %+v", r)
	}
	if msgs[0].Time.Unix() != 1796670110 {
		t.Errorf("time = %v", msgs[0].Time)
	}
}

func TestIndexAgyTitlesFromPromptOrCache(t *testing.T) {
	path := agyFixture(t)
	info := Info{Source: Agy, Path: path}
	if err := indexAgy(path, &info, nil); err != nil || info.Title != "list the files" {
		t.Fatalf("title = %q, err %v", info.Title, err)
	}
	info = Info{Source: Agy, Path: path}
	meta := map[string]agyMeta{info.ID(): {Title: "List Files", CWD: "/work"}}
	if err := indexAgy(path, &info, meta); err != nil || info.Title != "List Files" || info.CWD != "/work" {
		t.Fatalf("info = %+v, err %v", info, err)
	}
}

func TestReadingAgyLeavesNoSidecars(t *testing.T) {
	path := agyFixture(t)
	if _, err := parseAgy(path); err != nil {
		t.Fatal(err)
	}
	for _, ext := range []string{"-wal", "-shm"} {
		if _, err := os.Stat(path + ext); err == nil {
			t.Errorf("reading created %s", path+ext)
		}
	}
}
