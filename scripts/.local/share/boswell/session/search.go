package session

import (
	"bytes"
	"io"
	"os"
	"runtime"
	"sort"
	"strings"
	"sync"
	"unicode"
	"unicode/utf8"
)

// Hit is a session that matched a search.
type Hit struct {
	Info Info
	// Count is how many messages matched the first term. Conversation is
	// how many of those were things you or the agent said, as opposed to
	// tool calls and their output.
	Count        int
	Conversation int
	// Message is the index of the first matching message, for jumping
	// straight to it.
	Message int
	// Snippet is a single line of context around the first match.
	Snippet string
}

// Terms splits a query into lowercase words. A session must contain every
// word to match.
func Terms(query string) []string {
	return strings.Fields(strings.ToLower(query))
}

// Search finds sessions whose conversation contains every word of query,
// ignoring case. The result keeps the order of infos.
//
// Sessions run to hundreds of megabytes, so each file is first scanned as
// raw bytes (cheap, parallel) and only files that pass are parsed to
// confirm the match lives in a message and not in bookkeeping JSON.
func Search(infos []Info, query string) []Hit {
	terms := Terms(query)
	if len(terms) == 0 {
		return nil
	}
	hits := make([]*Hit, len(infos))
	var wg sync.WaitGroup
	jobs := make(chan int)
	for range runtime.NumCPU() {
		wg.Go(func() {
			buf := make([]byte, 0, 1<<20)
			for i := range jobs {
				// Antigravity's text is split between the db and its -wal
				// file, so a raw scan would miss the newest steps.
				if infos[i].Source != Agy {
					ok, scratch := fileContainsAll(infos[i].Path, terms, buf)
					buf = scratch
					if !ok {
						continue
					}
				}
				msgs, err := Load(infos[i])
				if err != nil {
					continue
				}
				if h := searchMessages(msgs, terms); h != nil {
					h.Info = infos[i]
					hits[i] = h
				}
			}
		})
	}
	for i := range infos {
		jobs <- i
	}
	close(jobs)
	wg.Wait()

	var out []Hit
	for _, h := range hits {
		if h != nil {
			out = append(out, *h)
		}
	}
	// Sessions where the words were said in conversation beat sessions that
	// only have them in tool output (source code, logs). Within each group
	// the newest comes first, which is the order infos already has.
	sort.SliceStable(out, func(i, j int) bool {
		return (out[i].Conversation > 0) && (out[j].Conversation == 0)
	})
	return out
}

// fileContainsAll reports whether every term appears somewhere in the file,
// reading it in chunks so a huge session never sits in memory. buf is
// scratch space the caller can reuse.
func fileContainsAll(path string, terms []string, buf []byte) (bool, []byte) {
	f, err := os.Open(path)
	if err != nil {
		return false, buf
	}
	defer f.Close()

	need := make(map[string]bool, len(terms))
	longest := 0
	for _, t := range terms {
		need[t] = true
		longest = max(longest, len(t))
	}
	const chunk = 1 << 20
	if cap(buf) < chunk+longest {
		buf = make([]byte, 0, chunk+longest)
	}
	raw := make([]byte, chunk)
	var tail []byte
	for len(need) > 0 {
		n, err := f.Read(raw)
		if n > 0 {
			// Prepend the previous chunk's end so a term cut by the chunk
			// boundary is still found.
			buf = append(buf[:0], tail...)
			buf = append(buf, raw[:n]...)
			lowerASCII(buf)
			for t := range need {
				if bytes.Contains(buf, []byte(t)) {
					delete(need, t)
				}
			}
			keep := min(longest-1, len(buf))
			tail = append(tail[:0], buf[len(buf)-keep:]...)
		}
		if err != nil {
			if err != io.EOF {
				return false, buf
			}
			break
		}
	}
	return len(need) == 0, buf
}

// lowerASCII lowercases ASCII letters in place. Terms are lowercased the
// same way for non-ASCII text via strings.ToLower, so this only has to be
// correct for the common case; the confirming pass is exact.
func lowerASCII(b []byte) {
	for i, c := range b {
		if 'A' <= c && c <= 'Z' {
			b[i] = c + 'a' - 'A'
		}
	}
}

// indexWord finds term in lower where it starts a word, so "mon" matches
// "monitor" but not "getUTCMonth". It returns -1 when there is none.
func indexWord(lower, term string) int {
	for from := 0; from < len(lower); {
		i := strings.Index(lower[from:], term)
		if i < 0 {
			return -1
		}
		pos := from + i
		if pos == 0 {
			return pos
		}
		r, _ := utf8.DecodeLastRuneInString(lower[:pos])
		if !unicode.IsLetter(r) && !unicode.IsDigit(r) {
			return pos
		}
		from = pos + 1
	}
	return -1
}

// searchMessages checks the parsed messages for the terms. Every term must
// appear at a word start in some message; the first term picks the
// snippet, preferring a line of conversation over tool output.
func searchMessages(msgs []Message, terms []string) *Hit {
	found := make([]bool, len(terms))
	h := &Hit{Message: -1}
	toolMsg, toolSnippet := -1, ""
	for i, m := range msgs {
		if m.Kind == KindThinking {
			continue
		}
		conversation := m.Kind == KindUser || m.Kind == KindAssistant
		text := m.Text
		if m.Kind == KindToolCall {
			text = m.Summary + "\n" + m.Text
		}
		lower := strings.ToLower(text)
		for ti, t := range terms {
			pos := indexWord(lower, t)
			if pos < 0 {
				continue
			}
			found[ti] = true
			if ti != 0 {
				continue
			}
			h.Count++
			snippet := snippetAround(text, lower, pos, len(t))
			if conversation {
				h.Conversation++
				if h.Message < 0 {
					h.Message, h.Snippet = i, snippet
				}
			} else if toolMsg < 0 {
				toolMsg, toolSnippet = i, snippet
			}
		}
	}
	for _, f := range found {
		if !f {
			return nil
		}
	}
	if h.Message < 0 {
		h.Message, h.Snippet = toolMsg, toolSnippet
	}
	return h
}

// snippetAround returns about 120 runes around a match, on one line.
// lower must be strings.ToLower(text); both are indexed by byte, which is
// only safe because ToLower keeps byte offsets for the text we see in
// practice, so offsets are clamped and re-aligned to rune boundaries.
func snippetAround(text, lower string, pos, n int) string {
	if len(lower) != len(text) {
		// ToLower changed byte lengths (rare Unicode case); the offsets do
		// not line up, so fall back to the lowered text itself.
		text = lower
	}
	const before, after = 40, 80
	start := max(0, pos-before)
	end := min(len(text), pos+n+after)
	for start > 0 && !utf8.RuneStart(text[start]) {
		start--
	}
	for end < len(text) && !utf8.RuneStart(text[end]) {
		end++
	}
	s := strings.Join(strings.Fields(text[start:end]), " ")
	if start > 0 {
		s = "..." + s
	}
	if end < len(text) {
		s += "..."
	}
	return s
}
