package render

import (
	"strings"
	"unicode/utf8"

	"github.com/charmbracelet/x/ansi"
)

// seg is one wrapped row: text is source[off:off+len(text)], so spans
// computed on the unwrapped line can be carried over by offset.
type seg struct {
	text string
	off  int
}

// wrapWords wraps one line of prose to width columns. It breaks only at
// spaces, so URLs and ticket ids like PROD-3345 stay whole; a single word
// wider than the window is split as a last resort. Leading indentation
// stays on the first row.
func wrapWords(s string, width int) []seg {
	width = max(width, 1)
	var out []seg
	start, end := -1, 0 // the row being built is s[start:end]
	flush := func() {
		if start >= 0 {
			out = append(out, seg{s[start:end], start})
		}
		start = -1
	}
	i := 0
	for i < len(s) && s[i] == ' ' {
		i++
	}
	if i > 0 && i < len(s) {
		start, end = 0, i
	}
	for i < len(s) {
		for i < len(s) && s[i] == ' ' {
			i++
		}
		if i >= len(s) {
			break
		}
		ws := i
		for i < len(s) && s[i] != ' ' {
			i++
		}
		we := i
		if start >= 0 && ansi.StringWidth(s[start:we]) <= width {
			end = we
			continue
		}
		flush()
		for ansi.StringWidth(s[ws:we]) > width {
			w, k := 0, ws
			for k < we {
				r, size := utf8.DecodeRuneInString(s[k:])
				rw := ansi.StringWidth(string(r))
				if w+rw > width && k > ws {
					break
				}
				w += rw
				k += size
			}
			out = append(out, seg{s[ws:k], ws})
			ws = k
		}
		start, end = ws, we
	}
	flush()
	if len(out) == 0 {
		out = []seg{{"", 0}}
	}
	return out
}

// wrapProse wraps text line by line with wrapWords, for text a person or
// agent wrote as sentences, where wrap would cut at hyphens.
func wrapProse(s string, width int) []string {
	var out []string
	for _, src := range strings.Split(sanitize(strings.TrimRight(s, "\n")), "\n") {
		for _, sg := range wrapWords(strings.TrimRight(src, " "), width) {
			out = append(out, sg.text)
		}
	}
	return out
}
