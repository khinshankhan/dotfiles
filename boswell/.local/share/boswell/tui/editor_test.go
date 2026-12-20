package tui

import (
	"context"
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

func TestEditorCommandRunsTheChosenEditor(t *testing.T) {
	// A stand-in for less, so the fallback can be told apart.
	bin := t.TempDir()
	if err := os.WriteFile(filepath.Join(bin, "less"), []byte("#!/bin/sh\nprintf 'less[%s]' \"$@\"\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	t.Setenv("PATH", bin+string(os.PathListSeparator)+os.Getenv("PATH"))

	tests := []struct {
		name, visual, editor, want string
	}{
		{"EDITOR", "", "printf 'e[%s]'", "e[/tmp/my file.txt]"},
		{"VISUAL comes before EDITOR", "printf 'v[%s]'", "printf 'e[%s]'", "v[/tmp/my file.txt]"},
		{"quoted and empty arguments survive", "", "printf '[%s]' -a '' -c", "[-a][][-c][/tmp/my file.txt]"},
		{"less when neither is set", "", "", "less[/tmp/my file.txt]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Setenv("VISUAL", tt.visual)
			t.Setenv("EDITOR", tt.editor)
			out, err := editorCommand("/tmp/my file.txt").Output()
			if err != nil {
				t.Fatal(err)
			}
			if string(out) != tt.want {
				t.Errorf("ran %q, want %q", out, tt.want)
			}
		})
	}
}

// untilEdited is the browser, quitting once the editor has closed.
type untilEdited struct{ tea.Model }

func (u untilEdited) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	next, cmd := u.Model.Update(msg)
	if _, ok := msg.(editedMsg); ok {
		cmd = tea.Quit
	}
	return untilEdited{next}, cmd
}

func TestVOpensACopyOfTheTranscriptAndCleansUp(t *testing.T) {
	tests := []struct {
		name, exit, footer string
	}{
		{"editor exits well", "0", "j/k scroll"},
		{"editor fails", "3", "editor: exit status 3 from '/"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			tmp, bin := t.TempDir(), t.TempDir()
			seen := filepath.Join(bin, "seen")
			editor := filepath.Join(bin, "editor")
			if err := os.WriteFile(editor, []byte("#!/bin/sh\ncp \"$2\" \"$1\"\nexit "+tt.exit+"\n"), 0o755); err != nil {
				t.Fatal(err)
			}
			t.Setenv("TMPDIR", tmp)
			t.Setenv("VISUAL", "'"+editor+"' '"+seen+"'")

			m := testModel(80, 18)
			opened, _ := m.Update(loadedMsg{
				info: session.Info{Source: session.Claude, Path: "/a", Title: "a session"},
				msgs: []session.Message{{Kind: session.KindUser, Text: "hello there"}},
			})
			ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
			defer cancel()
			p := tea.NewProgram(untilEdited{opened}, tea.WithContext(ctx), tea.WithInput(nil), tea.WithOutput(io.Discard), tea.WithWindowSize(80, 18))
			go p.Send(key("v"))
			final, err := p.Run()
			if err != nil {
				t.Fatalf("the editor never came back: %v", err)
			}

			text, err := os.ReadFile(seen)
			if err != nil {
				t.Fatal(err)
			}
			if !strings.Contains(string(text), "hello there") {
				t.Errorf("the editor was given %q, not the transcript", text)
			}
			left, err := os.ReadDir(tmp)
			if err != nil {
				t.Fatal(err)
			}
			if len(left) != 0 {
				t.Errorf("%s was left behind", left[0].Name())
			}
			screen := strings.Split(ansi.Strip(final.View().Content), "\n")
			if footer := screen[len(screen)-1]; !strings.Contains(footer, tt.footer) {
				t.Errorf("footer %q does not say %q", footer, tt.footer)
			}
		})
	}
}

// Closing the terminal hangs up boswell and the shell running the editor, so
// boswell isn't there to remove the copy.
func TestTheCopyGoesWhenTheTerminalCloses(t *testing.T) {
	path := filepath.Join(t.TempDir(), "copy.txt")
	if err := os.WriteFile(path, []byte("hello"), 0o600); err != nil {
		t.Fatal(err)
	}
	t.Setenv("VISUAL", "kill -HUP $$; :")
	if err := editorCommand(path).Run(); err == nil {
		t.Error("the hang-up was not reported")
	}
	if _, err := os.Stat(path); !os.IsNotExist(err) {
		t.Errorf("the copy is still there: %v", err)
	}
}

// Ctrl-c in less stops a search, and reaches the shell around it as well. The
// shell must wait for the editor, or both would read the terminal at once.
func TestCtrlCLeavesTheEditorRunning(t *testing.T) {
	path := filepath.Join(t.TempDir(), "copy.txt")
	if err := os.WriteFile(path, []byte("hello"), 0o600); err != nil {
		t.Fatal(err)
	}
	t.Setenv("VISUAL", "kill -INT $$; cat")
	out, err := editorCommand(path).Output()
	if err != nil || string(out) != "hello" {
		t.Errorf("the editor showed %q, error %v; want hello", out, err)
	}
}
