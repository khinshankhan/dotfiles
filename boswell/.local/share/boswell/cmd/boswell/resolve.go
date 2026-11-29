package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/khinshankhan/boswell/session"
)

// minIDPrefix keeps a short prefix from matching sessions by accident.
const minIDPrefix = 4

// resolveSession finds the session a reference names: a path to a log, a
// full session id, or the start of one that no other session shares.
func resolveSession(infos []session.Info, ref, home string) (session.Info, error) {
	if abs, err := filepath.Abs(ref); err == nil {
		for _, in := range infos {
			if in.Path == abs {
				return in, nil
			}
		}
		if st, err := os.Stat(abs); err == nil && !st.IsDir() {
			return session.Info{Path: abs, Source: sourceOf(abs, home), Modified: st.ModTime(), Size: st.Size()}, nil
		}
	}
	want := strings.ToLower(ref)
	var found []session.Info
	for _, in := range infos {
		id := strings.ToLower(in.ID())
		if id == want {
			return in, nil
		}
		if len(want) >= minIDPrefix && strings.HasPrefix(id, want) {
			found = append(found, in)
		}
	}
	switch {
	case len(found) == 1:
		return found[0], nil
	case len(found) > 1:
		var b strings.Builder
		fmt.Fprintf(&b, "%q matches %d sessions:", ref, len(found))
		for _, in := range found {
			fmt.Fprintf(&b, "\n  %s  %-6s  %s", in.ID(), in.Source, in.Title)
		}
		return session.Info{}, fmt.Errorf("%s", b.String())
	case len(want) < minIDPrefix:
		return session.Info{}, fmt.Errorf("%q is not a file, and an id prefix needs at least %d characters", ref, minIDPrefix)
	}
	return session.Info{}, fmt.Errorf("no session with id or path %q", ref)
}
