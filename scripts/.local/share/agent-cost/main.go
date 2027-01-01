// Command agent-cost shows what Claude Code sessions cost, and why.
package main

import (
	"bufio"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"
)

const help = `agent-cost -- what Claude Code sessions cost, and why. No model involved.

  agent-cost [--days N] [--project TEXT]  where it went, last 7 days
  agent-cost SESSION                      one session
  agent-cost BEFORE AFTER                 compare, one row per argument

SESSION is an id or the start of one. Join ids with commas to count them as
one (eg a loop that opens a new chat every time). --all prints every row.

  write       new context going into the cache
  read        the whole context sent again, on every call
  rebuilt     context paid for twice, mostly because the cache ran out
  median run  the number to compare for a loop; totals depend on how long it ran
  started by  you, a wakeup (loop or timer), a finished task, another agent

Dollars are API list price, not what a subscription charges: use them to
compare. Claude Code logs only. Web search fees are left out.
`

type options struct {
	days     int
	project  string
	all      bool
	sessions []string
}

func main() {
	out := bufio.NewWriter(os.Stdout)
	err := errors.Join(execute(os.Args[1:], out), out.Flush())
	if err != nil {
		fmt.Fprintln(os.Stderr, "agent-cost:", err)
		os.Exit(1)
	}
}

func execute(args []string, w io.Writer) error {
	opts, err := parseArgs(args)
	if errors.Is(err, errHelp) {
		fmt.Fprint(w, help)
		return nil
	}
	if err != nil {
		return err
	}
	root, err := logRoot()
	if err != nil {
		return err
	}
	if len(opts.sessions) == 0 {
		return summary(w, root, opts, time.Now())
	}
	groups, err := findGroups(root, opts.sessions)
	if err != nil {
		return err
	}
	if len(groups) == 1 && len(groups[0].sessions) == 1 {
		showSession(w, groups[0].sessions[0], opts.all)
		return nil
	}
	compare(w, groups)
	return nil
}

var errHelp = errors.New("help")

// parseArgs takes options before or after the session ids.
func parseArgs(args []string) (options, error) {
	opts := options{days: 7}
	for i := 0; i < len(args); i++ {
		switch arg := args[i]; arg {
		case "help", "-h", "--help":
			return opts, errHelp
		case "--all":
			opts.all = true
		case "--days", "--project":
			i++
			if i == len(args) {
				return opts, fmt.Errorf("%s needs a value", arg)
			}
			if arg == "--project" {
				opts.project = args[i]
				continue
			}
			days, err := strconv.Atoi(args[i])
			if err != nil || days < 1 {
				return opts, errors.New("--days takes a whole number of days")
			}
			opts.days = days
		default:
			if strings.HasPrefix(arg, "-") {
				return opts, fmt.Errorf("unknown option %s (see agent-cost --help)", arg)
			}
			opts.sessions = append(opts.sessions, arg)
		}
	}
	return opts, nil
}

// logRoot is the folder Claude Code keeps its session logs in.
func logRoot() (string, error) {
	dir := os.Getenv("CLAUDE_CONFIG_DIR")
	if dir == "" {
		home, err := os.UserHomeDir()
		if err != nil {
			return "", err
		}
		dir = filepath.Join(home, ".claude")
	}
	return filepath.Join(dir, "projects"), nil
}
