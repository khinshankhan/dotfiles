# boswell

Browse and search your old Claude Code, Codex, pi and Antigravity (`agy`)
sessions from one terminal UI.

```
make install      # puts boswell in ~/.local/bin (PREFIX=... to change)
boswell           # open the browser
```

Sessions are read in place from each agent's own log directory
(`~/.claude/projects`, `~/.codex/sessions`, `~/.pi/agent/sessions`,
`~/.gemini/antigravity-cli/conversations`), honoring `CLAUDE_CONFIG_DIR`,
`CODEX_HOME` and `PI_CODING_AGENT_DIR`. Nothing is copied or modified.
Antigravity keeps each conversation in a SQLite file; boswell opens it
read-only, and takes the title and directory from the CLI's own cache.

## The browser

The list shows every session, newest first, with the agent, the directory it
ran in, its short session id and its title. A green dot marks a session that
is open right now (orange while it is working a turn). Claude Code reports
this exactly; for Codex, pi and Antigravity a session counts as live when its log was
written in the last two minutes.

| key           | action                                              |
| ------------- | --------------------------------------------------- |
| `j` `k`       | move (arrows, `ctrl-d`/`ctrl-u`, `g`/`G` also work) |
| `enter`       | open the session                                    |
| `/`           | filter by agent, directory, title and id as you type; `enter` opens the selected session |
| `s`           | search the contents of every session                |
| `o`           | show only open sessions                             |
| `i`           | copy the session id                                 |
| `tab` `shift-tab` | switch tab: all, claude, codex, pi, agy (or `1`-`5`) |
| `r`           | print and copy the command that resumes the session |
| `esc`         | clear the filter or search                          |
| `q`           | quit                                                |

`s` takes words that must all appear (case-insensitive). The list narrows to
matching sessions with a snippet under each, and opening one jumps to the
first match.

In an open transcript:

| key           | action                                              |
| ------------- | --------------------------------------------------- |
| `j` `k` `space` `b` | scroll                                        |
| `[` `]`       | previous and next prompt of yours                   |
| `{` `}`       | previous and next message: a prompt, a reply, a run of calls |
| `/`           | search the transcript; `n` and `N` step through     |
| `tab` `shift-tab` | select the next or previous folded run or call  |
| `e` `enter`   | open or fold the selected run or call (or click it) |
| `t`           | tool display: grouped, compact, short, full, hidden |
| `T`           | show or hide thinking                               |
| `m`           | show or hide injected context (AGENTS.md and such)  |
| `o`           | open every image on screen in the system viewer     |
| `y` `Y`       | copy the message at the top, or the whole transcript|
| `v`           | open the transcript, as shown, in `$VISUAL`, `$EDITOR` or `less` |
| `i`           | copy the session id                                 |
| `r`           | print and copy the resume command                   |
| `M`           | turn mouse capture off or on (wheel scrolls; off lets you select text) |
| `q` `esc`     | back to the list                                    |

The header shows the full session id, which prompt you are in (`turn 4/12`)
and how far down the transcript you are. Each run of tool calls is folded into
one line like `> ran 3 shell commands, read 2 files` so the conversation is
easy to scan; opening a run lists its calls, and opening a call shows its full input and
output. Foldable lines light up under the mouse, and each attached image is its
own line you can click (or select and `e`) to open just that one. A transcript search opens whatever it matches inside. Failed runs are marked `N failed`.
Pastes longer than ten lines are folded until `t` reaches full.

Web links in a transcript are clickable. They are marked as hyperlinks, so a
terminal that supports them underlines one under the mouse and opens it on
cmd-click, and boswell also underlines the link under the pointer and opens it
on a click (on a line that folds, hold a modifier key so a bare click still
folds). In terminals that support it the cursor turns into a hand over links
and foldable lines.

`r` ends boswell and prints something like
`cd ~/code/app && claude --resume <id>`, also copied to the clipboard.

## From the shell

```
boswell ls [-n N] [-a AGENT] [--json]            list sessions
boswell search [-n N] [-a AGENT] [--json] words  sessions whose text has every word
boswell cat [--json] <id|path>                   one session as text or JSON
```

`cat` takes a session id, or the start of one (four characters or more, and
no other session may share it), as well as a path to a log.

With `--json` each command prints one JSON document, for scripts and bots:

- `ls` and `search` print an array of sessions with `id`, `agent`, `path`,
  `cwd`, `title`, `started`, `modified`, `size`, `state` (`closed`, `recent`,
  `idle` or `busy`), `open` and the `resume` command. Search results add
  `matches`, `first_message` and `snippet`.
- `cat` prints `{"session": {...}, "messages": [...]}`. A message has `index`,
  `kind` (`user`, `assistant`, `thinking`, `tool_call`, `tool_result`, `meta`),
  `time`, `name`, `call_id`, `summary`, `text`, `is_error` and the size and
  type of any `images`.

```
boswell ls --json | jq -r '.[] | select(.open) | "\(.id) \(.title)"'
boswell cat --json 1581d2e0 | jq -r '.messages[] | select(.kind=="user") | .text'
```

## Development

```
make build        # bin/boswell
make run          # build and launch (ARGS="ls" to pass arguments)
make check        # gofmt, go vet, go test
make cross        # prove the cgo-free build on linux and darwin
```

The code is split by what it depends on:

```
cmd/boswell/   entry point: no arguments opens the browser, otherwise cli
session/       find and read Claude Code, Codex, pi and Antigravity sessions
render/        lay messages out as rows of text (markdown, wrapping, folds)
tui/           the Bubble Tea browser and viewer
cli/           ls, search and cat, with JSON output
```

## License

Apache-2.0. See [LICENSE](./LICENSE). If applicable, see [NOTICE](./NOTICE).
