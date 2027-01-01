package main

import (
	"cmp"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"sync"
	"time"
)

// A smaller miss is normal churn at the end of the prompt.
const rebuildMin = 5000

// run is what one message set off: its calls, subagents' included.
type run struct {
	start
	calls []*call
}

type session struct {
	id    string
	cwd   string
	runs  []run
	own   float64 // Claude Code's own count
	ownAt time.Time
}

func (s session) calls() []*call {
	var calls []*call
	for _, r := range s.runs {
		calls = append(calls, r.calls...)
	}
	return calls
}

// context is how big the chat was when the run began.
func (r run) context() int {
	for _, c := range r.calls {
		if c.main {
			return c.usage.context()
		}
	}
	return 0
}

func byTime(a, b *call) int {
	return a.at.Compare(b.at)
}

// loadSession reads a session's log and those of its subagents.
func loadSession(path string) (session, error) {
	log, err := readLog(path)
	if err != nil {
		return session{}, err
	}
	s := session{id: strings.TrimSuffix(filepath.Base(path), ".jsonl"), cwd: log.cwd, ownAt: log.ownAt}
	for _, usd := range log.own {
		s.own += usd
	}

	calls := log.calls
	slices.SortStableFunc(calls, byTime)
	markRebuilt(calls, log.summaries)
	seen := map[string]bool{}
	for i, c := range calls {
		c.main, c.opens = true, i == 0
		seen[c.id] = true
	}
	subagents, err := findLogs(filepath.Join(strings.TrimSuffix(path, ".jsonl"), "subagents"))
	if err != nil {
		return session{}, err
	}
	for _, sub := range subagents {
		subLog, err := readLog(sub)
		if err != nil {
			return session{}, err
		}
		for _, c := range subLog.calls {
			// a forked agent's log repeats the calls it was copied from
			if !seen[c.id] {
				seen[c.id] = true
				calls = append(calls, c)
			}
		}
	}
	slices.SortStableFunc(calls, byTime)
	s.runs = splitRuns(calls, log.starts)
	return s, nil
}

// findLogs lists the logs anywhere under dir, which may not exist.
func findLogs(dir string) ([]string, error) {
	var paths []string
	err := filepath.WalkDir(dir, func(path string, _ fs.DirEntry, err error) error {
		if os.IsNotExist(err) {
			return nil
		}
		if err == nil && filepath.Ext(path) == ".jsonl" {
			paths = append(paths, path)
		}
		return err
	})
	return paths, err
}

// markRebuilt finds context that had been cached and was written again.
func markRebuilt(calls []*call, summaries []time.Time) {
	for i := 1; i < len(calls); i++ {
		prev, c := calls[i-1], calls[i]
		// a summary starts a new, smaller context
		if slices.ContainsFunc(summaries, func(at time.Time) bool {
			return !at.Before(prev.at) && !at.After(c.at)
		}) {
			continue
		}
		again := min(prev.usage.context()-c.usage.Read, c.usage.Write)
		if again >= rebuildMin {
			c.rebuilt, c.gap = again, c.at.Sub(prev.at)
		}
	}
}

// splitRuns gives each call to the latest start before it. Both are in order.
func splitRuns(calls []*call, starts []start) []run {
	slices.SortStableFunc(starts, func(a, b start) int { return a.at.Compare(b.at) })
	var runs []run
	current, used := run{start: start{by: "other"}}, 0
	flush := func() {
		if len(current.calls) > 0 {
			if current.at.IsZero() {
				current.at = current.calls[0].at
			}
			runs = append(runs, current)
		}
	}
	for _, c := range calls {
		for used < len(starts) && !starts[used].at.After(c.at) {
			flush()
			current = run{start: starts[used]}
			used++
		}
		current.calls = append(current.calls, c)
	}
	flush()
	return runs
}

// loadAll loads sessions a few at a time, keeping their order.
func loadAll(paths []string) ([]session, error) {
	sessions, errs := make([]session, len(paths)), make([]error, len(paths))
	slots := make(chan struct{}, max(1, runtime.NumCPU()/2))
	var wg sync.WaitGroup
	for i, path := range paths {
		wg.Add(1)
		slots <- struct{}{}
		go func() {
			defer wg.Done()
			sessions[i], errs[i] = loadSession(path)
			<-slots
		}()
	}
	wg.Wait()
	for _, err := range errs {
		if err != nil {
			return nil, err
		}
	}
	return sessions, nil
}

// recent loads sessions touched since cut, keeping only the calls after it.
func recent(root, project string, cut time.Time) ([]session, error) {
	paths, err := filepath.Glob(filepath.Join(root, "*", "*.jsonl"))
	if err != nil {
		return nil, err
	}
	paths = slices.DeleteFunc(paths, func(path string) bool {
		info, err := os.Stat(path)
		return err != nil || info.ModTime().Before(cut)
	})
	all, err := loadAll(paths)
	if err != nil {
		return nil, err
	}
	all = slices.DeleteFunc(all, func(s session) bool {
		return len(s.runs) == 0 || !strings.Contains(s.cwd, project)
	})
	slices.SortFunc(all, func(a, b session) int {
		return cmp.Or(a.runs[0].calls[0].at.Compare(b.runs[0].calls[0].at), cmp.Compare(a.id, b.id))
	})

	// a forked session repeats the calls it was copied from
	seen := map[string]bool{}
	var kept []session
	for _, s := range all {
		var runs []run
		for _, r := range s.runs {
			r.calls = slices.DeleteFunc(r.calls, func(c *call) bool {
				if c.at.Before(cut) || seen[c.id] {
					return true
				}
				seen[c.id] = true
				return false
			})
			if len(r.calls) > 0 {
				runs = append(runs, r)
			}
		}
		if s.runs = runs; len(runs) > 0 {
			kept = append(kept, s)
		}
	}
	return kept, nil
}

// group is one argument: a session, or several counted as one.
type group struct {
	name     string
	sessions []session
}

func allRuns(sessions []session) []run {
	var runs []run
	for _, s := range sessions {
		runs = append(runs, s.runs...)
	}
	return runs
}

func allCalls(runs []run) []*call {
	var calls []*call
	for _, r := range runs {
		calls = append(calls, r.calls...)
	}
	return calls
}

func findGroups(root string, args []string) ([]group, error) {
	var groups []group
	for _, arg := range args {
		g := group{name: arg}
		for _, prefix := range strings.Split(arg, ",") {
			path, err := findSession(root, prefix)
			if err != nil {
				return nil, err
			}
			s, err := loadSession(path)
			if err != nil {
				return nil, err
			}
			if len(s.runs) == 0 {
				return nil, fmt.Errorf("%s: no model calls in that session", prefix)
			}
			g.sessions = append(g.sessions, s)
		}
		groups = append(groups, g)
	}
	return groups, nil
}

// findSession is the one log whose id starts with prefix.
func findSession(root, prefix string) (string, error) {
	if prefix == "" || strings.ContainsAny(prefix, `/\*?[`) {
		return "", fmt.Errorf("not a session id: %q", prefix)
	}
	paths, err := filepath.Glob(filepath.Join(root, "*", prefix+"*.jsonl"))
	if err != nil {
		return "", err
	}
	if len(paths) != 1 {
		return "", fmt.Errorf("%s: %d sessions start with that in %s", prefix, len(paths), root)
	}
	return paths[0], nil
}
