package main

import (
	"cmp"
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"regexp"
	"slices"
	"strings"
	"time"
)

// Cache writes last an hour here, so a longer quiet spell loses them.
const cacheLife = time.Hour

// totals adds up calls. Those without a price count as calls only.
type totals struct {
	cost
	calls      int
	rebuilt    int
	rebuiltUSD float64
}

func addUp(calls []*call) totals {
	var t totals
	for _, c := range calls {
		t.calls++
		if !c.priced {
			continue
		}
		t.write += c.cost.write
		t.read += c.cost.read
		t.output += c.cost.output
		t.input += c.cost.input
		if c.rebuilt > 0 {
			t.rebuilt += c.rebuilt
			t.rebuiltUSD += c.cost.write * float64(c.rebuilt) / float64(c.usage.Write)
		}
	}
	return t
}

// shares is the write, read and output columns.
func (t totals) shares() []string {
	return []string{percent(t.write, t.total()), percent(t.read, t.total()), percent(t.output, t.total())}
}

func medianRun(runs []run) (usd, context float64) {
	var usds, contexts []float64
	for _, r := range runs {
		usds = append(usds, addUp(r.calls).total())
		contexts = append(contexts, float64(r.context()))
	}
	return median(usds), median(contexts)
}

// firstN is every row, or the first n.
func firstN[T any](rows []T, n int, all bool) []T {
	if all {
		return rows
	}
	return rows[:min(n, len(rows))]
}

func summary(w io.Writer, root string, opts options, now time.Time) error {
	sessions, err := recent(root, opts.project, now.AddDate(0, 0, -opts.days))
	if err != nil {
		return err
	}
	if len(sessions) == 0 {
		return errors.New("no sessions in that window")
	}
	runs := allRuns(sessions)
	calls := allCalls(runs)
	t := addUp(calls)
	share := t.shares()
	var opens []float64
	var subagents []*call
	for _, c := range calls {
		if c.opens {
			opens = append(opens, c.cost.total())
		}
		if !c.main {
			subagents = append(subagents, c)
		}
	}
	fmt.Fprintf(w, "Last %d days: %s over %d sessions and %d calls, at API list price.\n", opts.days, usd(t.total()), len(sessions), t.calls)
	fmt.Fprintf(w, "Cache writes %s, cache reads %s, output %s. Subagents: %s.\n", share[0], share[1], share[2], usd(addUp(subagents).total()))
	if len(opens) > 0 {
		fmt.Fprintf(w, "Opening a chat (the first call): %s each at the median, %s for %d.\n", usd(median(opens)), usd(sum(opens)), len(opens))
	}
	showRebuilt(w, calls)
	warnUnpriced(w, calls)
	fmt.Fprintln(w)

	showStartedBy(w, runs)
	projects, models := map[string][]*call{}, map[string][]*call{}
	for _, s := range sessions {
		projects[projectOf(s)] = append(projects[projectOf(s)], s.calls()...)
	}
	showCosts(w, "project", projects, opts.all)
	if opts.all {
		for _, c := range calls {
			models[c.model] = append(models[c.model], c)
		}
		showCosts(w, "model", models, true)
	}

	slices.SortStableFunc(sessions, func(a, b session) int {
		return cmp.Compare(addUp(b.calls()).total(), addUp(a.calls()).total())
	})
	rows := [][]string{{"session", "runs", "cost", "write", "read", "output", "rebuilt", "project"}}
	for _, s := range firstN(sessions, 5, opts.all) {
		t := addUp(s.calls())
		rows = append(rows, slices.Concat([]string{s.id[:min(8, len(s.id))], fmt.Sprint(len(s.runs)), usd(t.total())}, t.shares(),
			[]string{usd(t.rebuiltUSD), projectOf(s)}))
	}
	table(w, rows)
	return nil
}

func showCosts(w io.Writer, title string, groups map[string][]*call, all bool) {
	sums := map[string]totals{}
	for name, calls := range groups {
		sums[name] = addUp(calls)
	}
	names := slices.SortedFunc(maps.Keys(sums), func(a, b string) int {
		return cmp.Or(cmp.Compare(sums[b].total(), sums[a].total()), cmp.Compare(a, b))
	})
	rows := [][]string{{title, "calls", "cost", "write", "read", "output"}}
	for _, name := range firstN(names, 3, all) {
		t := sums[name]
		rows = append(rows, slices.Concat([]string{name, fmt.Sprint(t.calls), usd(t.total())}, t.shares()))
	}
	table(w, rows)
}

func showStartedBy(w io.Writer, runs []run) {
	groups, sums := map[string][]run{}, map[string]totals{}
	for _, r := range runs {
		groups[r.by] = append(groups[r.by], r)
	}
	for by, rs := range groups {
		sums[by] = addUp(allCalls(rs))
	}
	names := slices.SortedFunc(maps.Keys(groups), func(a, b string) int {
		return cmp.Or(cmp.Compare(sums[b].total(), sums[a].total()), cmp.Compare(a, b))
	})
	rows := [][]string{{"started by", "runs", "median run", "median context", "cost", "write", "read", "output"}}
	for _, by := range names {
		each, context := medianRun(groups[by])
		rows = append(rows, slices.Concat([]string{by, fmt.Sprint(len(groups[by])), usd(each), thousands(context), usd(sums[by].total())}, sums[by].shares()))
	}
	table(w, rows)
}

func showSession(w io.Writer, s session, all bool) {
	fmt.Fprintf(w, "%s  %s\n\n", s.id, s.cwd)
	shown := slices.Clone(s.runs)
	if !all {
		slices.SortStableFunc(shown, func(a, b run) int {
			return cmp.Compare(addUp(b.calls).total(), addUp(a.calls).total())
		})
		shown = firstN(shown, 5, false)
		fmt.Fprintf(w, "Costliest %d of %d runs:\n", len(shown), len(s.runs))
	}
	rows := [][]string{{"run", "started by", "calls", "context", "cost", "write", "read", "output", "rebuilt", "text"}}
	for _, r := range shown {
		t, rebuilt := addUp(r.calls), ""
		if t.rebuilt > 0 {
			rebuilt = thousands(float64(t.rebuilt))
		}
		rows = append(rows, slices.Concat([]string{clock(r.at), r.by, fmt.Sprint(t.calls), thousands(float64(r.context())), usd(t.total())},
			t.shares(), []string{rebuilt, r.text}))
	}
	table(w, rows)
	showStartedBy(w, s.runs)

	calls := s.calls()
	fmt.Fprintf(w, "Total %s\n", usd(addUp(calls).total()))
	if !s.ownAt.IsZero() {
		then := slices.DeleteFunc(slices.Clone(calls), func(c *call) bool { return c.at.After(s.ownAt) })
		fmt.Fprintf(w, "Claude Code's own count at %s was %s, this one was %s. The gap is background calls the log leaves out.\n",
			clock(s.ownAt), usd(s.own), usd(addUp(then).total()))
	}
	showRebuilt(w, calls)
	warnUnpriced(w, calls)
}

func compare(w io.Writer, groups []group) {
	rows := [][]string{{"session", "runs", "calls", "cost", "median run", "median context", "write", "read", "output", "rebuilt"}}
	var every []*call
	for _, g := range groups {
		runs := allRuns(g.sessions)
		calls := allCalls(runs)
		every = append(every, calls...)
		t := addUp(calls)
		each, context := medianRun(runs)
		rows = append(rows, slices.Concat([]string{g.name[:min(24, len(g.name))], fmt.Sprint(len(runs)), fmt.Sprint(t.calls), usd(t.total()), usd(each), thousands(context)},
			t.shares(), []string{usd(t.rebuiltUSD)}))
	}
	table(w, rows)
	warnUnpriced(w, every)
}

func showRebuilt(w io.Writer, calls []*call) {
	var again, late []*call
	for _, c := range calls {
		if c.rebuilt == 0 || !c.priced {
			continue
		}
		again = append(again, c)
		if c.gap >= cacheLife {
			late = append(late, c)
		}
	}
	if len(again) == 0 {
		return
	}
	paid := addUp(again).rebuiltUSD
	fmt.Fprintf(w, "Written again though it had been cached: %s (%s of the total), %d times. %s of it, %d times, came after an hour or more of quiet.\n",
		usd(paid), percent(paid, addUp(calls).total()), len(again), usd(addUp(late).rebuiltUSD), len(late))
}

func warnUnpriced(w io.Writer, calls []*call) {
	missing := map[string]int{}
	for _, c := range calls {
		if !c.priced {
			missing[c.model]++
		}
	}
	for _, model := range slices.Sorted(maps.Keys(missing)) {
		fmt.Fprintf(w, "NOT COUNTED: %d calls on %s, which has no price in agent-cost\n", missing[model], model)
	}
}

// checkouts of one repo count as one project
var checkout = regexp.MustCompile(`/(lane\.|\.claude/worktrees/).*`)

func projectOf(s session) string {
	path := cmp.Or(s.cwd, "?")
	if home, err := os.UserHomeDir(); err == nil && strings.HasPrefix(path, home) {
		path = "~" + path[len(home):]
	}
	return checkout.ReplaceAllString(path, "")
}
