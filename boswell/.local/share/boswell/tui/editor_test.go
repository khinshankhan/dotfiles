package tui

import (
	"os"
	"path/filepath"
	"testing"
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
