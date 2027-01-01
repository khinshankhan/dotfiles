package tui

import (
	"fmt"
	"os"
	"os/exec"

	tea "charm.land/bubbletea/v2"
)

// editedMsg reports that the editor opened with v has closed.
type editedMsg struct{ err error }

// openInEditor hands text to the person's editor and brings boswell back
// when it exits. The editor gets a copy, removed afterwards, so nothing it
// does can change the session log.
func openInEditor(text string) tea.Cmd {
	f, err := os.CreateTemp("", "boswell-*.txt")
	if err != nil {
		return func() tea.Msg { return editedMsg{err} }
	}
	path := f.Name()
	_, err = f.WriteString(text)
	if cerr := f.Close(); err == nil {
		err = cerr
	}
	if err != nil {
		os.Remove(path)
		return func() tea.Msg { return editedMsg{err} }
	}
	return tea.ExecProcess(editorCommand(path), func(err error) tea.Msg {
		os.Remove(path)
		if err != nil {
			err = fmt.Errorf("%w from %s", err, editor())
		}
		return editedMsg{err}
	})
}

// editor is the command to open a file with: $VISUAL, then $EDITOR, then less.
func editor() string {
	for _, name := range []string{"VISUAL", "EDITOR"} {
		if v := os.Getenv(name); v != "" {
			return v
		}
	}
	return "less"
}

// editorCommand opens path in the person's editor. The shell splits the
// command, as git does, because editors are often set with arguments:
//
//	emacsclient -a '' -c
//
// The shell puts the terminal's modes back, as Bubble Tea takes whatever the
// editor leaves to be how it found them: an editor that crashed in raw mode
// left the person's shell in it. It outlives boswell when the terminal
// closes, so it removes path too. It catches ctrl-c, which reaches it as well
// as the editor, only to keep waiting: in less, ctrl-c stops a search.
func editorCommand(path string) *exec.Cmd {
	const setup = `modes=$(stty -g 2>/dev/null)
trap 'rm -f "$1"; [ -z "$modes" ] || stty "$modes" 2>/dev/null' EXIT
trap 'exit 129' HUP TERM
trap : INT QUIT
`
	return exec.Command("sh", "-c", setup+editor()+` "$1"`, "sh", path)
}
