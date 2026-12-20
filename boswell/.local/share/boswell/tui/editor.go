package tui

import (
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
		return editedMsg{err}
	})
}

// editorCommand opens path in $VISUAL, then $EDITOR, then less. The shell
// splits the variable, as git does, because editors are often set with
// arguments: "emacsclient -a ” -c".
func editorCommand(path string) *exec.Cmd {
	editor := "less"
	for _, name := range []string{"VISUAL", "EDITOR"} {
		if v := os.Getenv(name); v != "" {
			editor = v
			break
		}
	}
	return exec.Command("sh", "-c", editor+` "$1"`, "sh", path)
}
