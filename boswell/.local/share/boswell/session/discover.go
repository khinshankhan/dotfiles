package session

import (
	"io/fs"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"sync"
)

// Root is a directory one agent writes its sessions under.
type Root struct {
	Source Source
	Dir    string
}

// DefaultRoots are the standard locations, honoring each tool's override
// variable where it has one.
func DefaultRoots(home string) []Root {
	claude := filepath.Join(home, ".claude")
	if dir := os.Getenv("CLAUDE_CONFIG_DIR"); dir != "" {
		claude = dir
	}
	codex := filepath.Join(home, ".codex")
	if dir := os.Getenv("CODEX_HOME"); dir != "" {
		codex = dir
	}
	pi := filepath.Join(home, ".pi", "agent")
	if dir := os.Getenv("PI_CODING_AGENT_DIR"); dir != "" {
		pi = dir
	}
	return []Root{
		{Source: Agy, Dir: agyRoot(home)},
		{Source: Claude, Dir: filepath.Join(claude, "projects")},
		{Source: Codex, Dir: filepath.Join(codex, "sessions")},
		{Source: Pi, Dir: filepath.Join(pi, "sessions")},
	}
}

// Discover finds every session under roots and indexes them in parallel.
// Missing roots are skipped: not everyone runs all three agents.
func Discover(roots []Root) ([]Info, error) {
	var infos []Info
	for _, root := range roots {
		err := filepath.WalkDir(root.Dir, func(path string, d fs.DirEntry, err error) error {
			if err != nil {
				if path == root.Dir && os.IsNotExist(err) {
					return filepath.SkipDir
				}
				return err
			}
			if d.IsDir() {
				// Claude keeps subagent transcripts and spilled tool output in
				// <session>/ next to <session>.jsonl; only top-level files are
				// sessions.
				if root.Source == Claude && path != root.Dir && filepath.Dir(path) != root.Dir {
					return filepath.SkipDir
				}
				return nil
			}
			// Antigravity's -wal and -shm files sit beside each .db.
			if !strings.HasSuffix(path, root.Source.ext()) {
				return nil
			}
			st, err := d.Info()
			if err != nil {
				return err
			}
			infos = append(infos, Info{Source: root.Source, Path: path, Modified: st.ModTime(), Size: st.Size()})
			return nil
		})
		if err != nil {
			return nil, err
		}
	}

	meta := map[string]agyMeta{}
	for _, root := range roots {
		if root.Source == Agy {
			meta = agyMetadata(root.Dir)
		}
	}
	var wg sync.WaitGroup
	jobs := make(chan int)
	for range runtime.NumCPU() {
		wg.Go(func() {
			for i := range jobs {
				index(&infos[i], meta)
			}
		})
	}
	for i := range infos {
		jobs <- i
	}
	close(jobs)
	wg.Wait()

	kept := infos[:0]
	for _, in := range infos {
		if !in.skip {
			kept = append(kept, in)
		}
	}
	infos = kept
	SortByModified(infos)
	return infos, nil
}

// index fills in what the list shows. A file that fails to read still
// lists, titled by its name, so nothing silently disappears.
func index(info *Info, meta map[string]agyMeta) {
	var err error
	switch info.Source {
	case Claude:
		err = indexClaude(info.Path, info)
	case Codex:
		err = indexCodex(info.Path, info)
	case Pi:
		err = indexPi(info.Path, info)
	case Agy:
		err = indexAgy(info.Path, info, meta)
	}
	if info.Title == "" || err != nil {
		info.Title = "(" + filepath.Base(info.Path) + ")"
	}
	if info.Started.IsZero() {
		info.Started = info.Modified
	}
}

// ext is the file extension a source's sessions use.
func (s Source) ext() string {
	if s == Agy {
		return ".db"
	}
	return ".jsonl"
}
