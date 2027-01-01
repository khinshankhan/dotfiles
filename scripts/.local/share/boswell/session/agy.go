package session

import (
	"database/sql"
	"encoding/json"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"google.golang.org/protobuf/encoding/protowire"
	_ "modernc.org/sqlite"
)

// Antigravity (agy) keeps each conversation in its own SQLite file under
// ~/.gemini/antigravity-cli/conversations, one row per step, each step a
// protobuf. There is no schema file; the field numbers below were read off
// real conversations. Step types: 14 the person's prompt, 15 a model turn
// (thinking, reply, tool calls), 132 a tool result, 101 a message the
// harness injected. Anything else is not shown.
const (
	agyUser   = 14
	agyModel  = 15
	agyResult = 132
	agyInject = 101
)

// pbField is one field of a protobuf message: a number and either a varint
// or a length-delimited payload.
type pbField struct {
	num   protowire.Number
	varn  uint64
	bytes []byte
	isLen bool
}

type pbMsg []pbField

// parsePB reads the top-level fields of a message. Bytes it cannot read end
// the message rather than failing: a half-decoded step still shows.
func parsePB(b []byte) pbMsg {
	var m pbMsg
	for len(b) > 0 {
		num, typ, n := protowire.ConsumeTag(b)
		if n < 0 {
			return m
		}
		b = b[n:]
		switch typ {
		case protowire.VarintType:
			v, n := protowire.ConsumeVarint(b)
			if n < 0 {
				return m
			}
			m = append(m, pbField{num: num, varn: v})
			b = b[n:]
		case protowire.BytesType:
			v, n := protowire.ConsumeBytes(b)
			if n < 0 {
				return m
			}
			m = append(m, pbField{num: num, bytes: v, isLen: true})
			b = b[n:]
		default:
			n := protowire.ConsumeFieldValue(num, typ, b)
			if n < 0 {
				return m
			}
			b = b[n:]
		}
	}
	return m
}

// all returns every length-delimited field numbered n, parsed as messages.
func (m pbMsg) all(n protowire.Number) []pbMsg {
	var out []pbMsg
	for _, f := range m {
		if f.num == n && f.isLen {
			out = append(out, parsePB(f.bytes))
		}
	}
	return out
}

func (m pbMsg) msg(n protowire.Number) pbMsg {
	if all := m.all(n); len(all) > 0 {
		return all[0]
	}
	return nil
}

func (m pbMsg) str(n protowire.Number) string {
	for _, f := range m {
		if f.num == n && f.isLen {
			return string(f.bytes)
		}
	}
	return ""
}

// when reads a protobuf Timestamp (seconds, nanos) out of field n.
func (m pbMsg) when(n protowire.Number) time.Time {
	ts := m.msg(n)
	var sec, nsec int64
	for _, f := range ts {
		switch f.num {
		case 1:
			sec = int64(f.varn)
		case 2:
			nsec = int64(f.varn)
		}
	}
	if sec == 0 {
		return time.Time{}
	}
	return time.Unix(sec, nsec)
}

// agyDB opens a conversation read-only. WAL is honored, so a conversation
// being written right now still reads.
func agyDB(path string) (*sql.DB, error) {
	// Opening a WAL database creates -wal and -shm files beside it, which
	// would litter a directory that is not ours. With no pending writes
	// everything is in the main file, so read it as an immutable file and
	// leave no trace; only a conversation being written needs WAL.
	query := "mode=ro&_pragma=busy_timeout(2000)"
	if st, err := os.Stat(path + "-wal"); err != nil || st.Size() == 0 {
		query = "mode=ro&immutable=1"
	}
	u := url.URL{Scheme: "file", Path: path, RawQuery: query}
	return sql.Open("sqlite", u.String())
}

// agyStep is a decoded row: its type and the message it holds.
type agyStep struct {
	typ  int
	body pbMsg
}

func agySteps(path string) ([]agyStep, error) {
	db, err := agyDB(path)
	if err != nil {
		return nil, err
	}
	defer db.Close()
	rows, err := db.Query(`SELECT step_type, step_payload FROM steps ORDER BY idx`)
	if err != nil {
		return nil, err
	}
	defer rows.Close()
	var steps []agyStep
	for rows.Next() {
		var s agyStep
		var payload []byte
		if err := rows.Scan(&s.typ, &payload); err != nil {
			return nil, err
		}
		s.body = parsePB(payload)
		steps = append(steps, s)
	}
	return steps, rows.Err()
}

// stepTime is when a step started; every step carries it in field 5.
func (s agyStep) stepTime() time.Time { return s.body.msg(5).when(1) }

var agyExitRE = regexp.MustCompile(`^Command exited with code (\d+)`)

func parseAgy(path string) ([]Message, error) {
	steps, err := agySteps(path)
	if err != nil {
		return nil, err
	}
	var msgs []Message
	for _, s := range steps {
		at := s.stepTime()
		switch s.typ {
		case agyUser:
			if text := s.body.msg(19).str(2); text != "" {
				msgs = append(msgs, Message{Kind: KindUser, Time: at, Text: text})
			}
		case agyModel:
			turn := s.body.msg(20)
			if t := turn.str(3); t != "" {
				msgs = append(msgs, Message{Kind: KindThinking, Time: at, Text: strings.TrimSpace(t)})
			}
			reply := turn.str(1)
			if reply == "" {
				reply = turn.str(8)
			}
			if reply != "" {
				msgs = append(msgs, Message{Kind: KindAssistant, Time: at, Text: reply})
			}
			for _, c := range turn.all(7) {
				args := c.str(3)
				msgs = append(msgs, Message{
					Kind: KindToolCall, Time: at, Name: c.str(2), CallID: c.str(1),
					Summary: agySummary(args), Text: args,
				})
			}
		case agyResult:
			call := s.body.msg(5).msg(4)
			out := s.body.msg(140)
			text := out.msg(2).str(1)
			m := Message{Kind: KindToolResult, Time: at, Name: call.str(2), CallID: call.str(1), Text: text}
			if mm := agyExitRE.FindStringSubmatch(text); mm != nil && mm[1] != "0" {
				m.IsError = true
			}
			msgs = append(msgs, m)
		case agyInject:
			if text := s.body.msg(114).str(1); text != "" {
				msgs = append(msgs, Message{Kind: KindMeta, Time: at, Text: text})
			}
		}
	}
	return msgs, nil
}

// agySummary is the one-line form of a tool call: its own toolSummary when
// the model wrote one, else the command or path.
func agySummary(args string) string {
	var a map[string]any
	if json.Unmarshal([]byte(args), &a) != nil {
		return ""
	}
	for _, k := range []string{"CommandLine", "Path", "AbsolutePath", "Query", "Url", "toolSummary"} {
		if s, ok := a[k].(string); ok && s != "" {
			return s
		}
	}
	return ""
}

// agyMeta is what the CLI caches about each conversation: the generated
// title and the workspace it ran in.
type agyMeta struct {
	Title string
	CWD   string
}

func agyMetadata(root string) map[string]agyMeta {
	out := map[string]agyMeta{}
	raw, err := os.ReadFile(filepath.Join(filepath.Dir(root), "cache", "conversation_metadata.json"))
	if err != nil {
		return out
	}
	var doc struct {
		Conversations map[string]struct {
			Summary *struct {
				Title         string
				WorkspaceURIs []string
			} `json:"summary"`
		} `json:"conversations"`
	}
	if json.Unmarshal(raw, &doc) != nil {
		return out
	}
	for id, c := range doc.Conversations {
		if c.Summary == nil {
			continue
		}
		m := agyMeta{Title: strings.TrimSpace(c.Summary.Title)}
		if len(c.Summary.WorkspaceURIs) > 0 {
			if u, err := url.Parse(c.Summary.WorkspaceURIs[0]); err == nil {
				m.CWD = u.Path
			}
		}
		out[id] = m
	}
	return out
}

// indexAgy fills the list fields. Conversations with no prompt (the CLI
// makes internal ones for its own use) are marked to be left out.
func indexAgy(path string, info *Info, meta map[string]agyMeta) error {
	// The newest steps live in the -wal file until it is checkpointed, so
	// the db's own mtime lags the real last write.
	// An empty -wal is just a sidecar a reader left behind.
	if st, err := os.Stat(path + "-wal"); err == nil && st.Size() > 0 {
		info.Size += st.Size()
		if st.ModTime().After(info.Modified) {
			info.Modified = st.ModTime()
		}
	}
	steps, err := agySteps(path)
	if err != nil {
		return err
	}
	for _, s := range steps {
		if s.typ != agyUser {
			continue
		}
		if text := s.body.msg(19).str(2); text != "" {
			info.Title = titleFrom(text)
			info.Started = s.stepTime()
			break
		}
	}
	if info.Title == "" {
		info.skip = true
		return nil
	}
	if m, ok := meta[info.ID()]; ok {
		if m.Title != "" {
			info.Title = m.Title
		}
		info.CWD = m.CWD
	}
	return nil
}

// agyRoot is where Antigravity keeps conversations.
func agyRoot(home string) string {
	return filepath.Join(home, ".gemini", "antigravity-cli", "conversations")
}
