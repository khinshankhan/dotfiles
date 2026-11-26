package session

import (
	"strings"
	"testing"
)

func TestClaudeToolResultsCarryTheirCallID(t *testing.T) {
	log := `{"type":"assistant","message":{"role":"assistant","content":[{"type":"tool_use","id":"t1","name":"Bash","input":{"command":"ls"}},{"type":"tool_use","id":"t2","name":"Read","input":{"file_path":"a.go"}}]}}
{"type":"user","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"t2","content":"file a"},{"type":"tool_result","tool_use_id":"t1","content":"dir b"}]}}
`
	msgs, err := parseClaude(strings.NewReader(log))
	if err != nil {
		t.Fatal(err)
	}
	var got []string
	for _, m := range msgs {
		got = append(got, m.Name+":"+m.CallID)
	}
	want := "Bash:t1 Read:t2 Read:t2 Bash:t1"
	if strings.Join(got, " ") != want {
		t.Errorf("got %v, want %s", got, want)
	}
}
