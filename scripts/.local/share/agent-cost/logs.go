package main

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"io"
	"os"
	"time"
)

// usage is the token count Claude Code logs for one call.
type usage struct {
	Input    int `json:"input_tokens"`
	Output   int `json:"output_tokens"`
	Read     int `json:"cache_read_input_tokens"`
	Write    int `json:"cache_creation_input_tokens"`
	WriteTTL struct {
		Hour int `json:"ephemeral_1h_input_tokens"`
	} `json:"cache_creation"`
	Geo   string `json:"inference_geo"`
	Speed string `json:"speed"`
}

// context is the size of the prompt.
func (u usage) context() int {
	return u.Input + u.Read + u.Write
}

type record struct {
	Type         string    `json:"type"`
	Timestamp    time.Time `json:"timestamp"`
	Cwd          string    `json:"cwd"`
	Summary      bool      `json:"isCompactSummary"`
	PromptSource string    `json:"promptSource"`
	Origin       struct {
		Kind string `json:"kind"`
	} `json:"origin"`
	Message struct {
		ID      string          `json:"id"`
		Model   string          `json:"model"`
		Usage   *usage          `json:"usage"`
		Content json.RawMessage `json:"content"`
	} `json:"message"`

	// on cost-state lines, Claude Code's own count
	StartTime int64   `json:"startTime"`
	TotalUSD  float64 `json:"totalCostUSD"`
}

// call is one request to a model.
type call struct {
	id      string
	at      time.Time
	model   string
	usage   usage
	cost    cost
	priced  bool
	main    bool          // not a subagent's
	opens   bool          // the first of its chat
	rebuilt int           // tokens the cache already held, written again
	gap     time.Duration // since the call before, when rebuilt
}

// start is a message that set the agent going.
type start struct {
	at   time.Time
	by   string
	text string
}

// logFile is what one log holds.
type logFile struct {
	cwd       string
	calls     []*call
	starts    []start
	summaries []time.Time
	// Claude Code's own count, by when it began: it restarts on a resume
	own   map[int64]float64
	ownAt time.Time
}

var (
	kinds = [][]byte{[]byte(`"type":"assistant"`), []byte(`"type":"user"`), []byte(`"type":"cost-state"`)}
	// these carry the bulk of a log and never start a run
	toolResult = []byte(`"type":"tool_result"`)
)

func wanted(line []byte) bool {
	for _, kind := range kinds {
		if bytes.Contains(line, kind) {
			return !bytes.Contains(line, toolResult)
		}
	}
	return false
}

func readLog(path string) (*logFile, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()

	log := &logFile{own: map[int64]float64{}}
	seen := map[string]*call{}
	var last time.Time
	r := bufio.NewReaderSize(f, 1<<20)
	for {
		line, err := r.ReadBytes('\n')
		var rec record
		// a line still being written doesn't parse; skip it
		if wanted(line) && json.Unmarshal(line, &rec) == nil {
			log.add(rec, seen, &last)
		}
		if errors.Is(err, io.EOF) {
			return log, nil
		}
		if err != nil {
			return nil, err
		}
	}
}

func (log *logFile) add(rec record, seen map[string]*call, last *time.Time) {
	if rec.Type == "cost-state" {
		log.own[rec.StartTime] = rec.TotalUSD
		log.ownAt = *last
		return
	}
	if rec.Timestamp.IsZero() {
		return
	}
	*last = rec.Timestamp
	if log.cwd == "" {
		log.cwd = rec.Cwd
	}
	switch rec.Type {
	case "user":
		if rec.Summary {
			log.summaries = append(log.summaries, rec.Timestamp)
		} else if by := startedBy(rec); by != "" {
			log.starts = append(log.starts, start{rec.Timestamp, by, preview(rec.Message.Content)})
		}
	case "assistant":
		m := rec.Message
		if m.Usage == nil || m.Model == "<synthetic>" {
			return
		}
		// one call spans several lines; the last has the final counts
		c := seen[m.ID]
		if c == nil {
			c = &call{id: m.ID, at: rec.Timestamp}
			seen[m.ID] = c
			log.calls = append(log.calls, c)
		}
		c.model, c.usage = m.Model, *m.Usage
		c.cost, c.priced = price(m.Model, *m.Usage)
	}
}

// startedBy names what sent a message, or "" when it didn't start a run.
func startedBy(rec record) string {
	switch rec.Origin.Kind {
	case "human":
		return "you"
	case "task-notification":
		return "task done"
	case "peer":
		return "agent message"
	}
	if rec.PromptSource == "system" {
		return "wakeup"
	}
	return ""
}
