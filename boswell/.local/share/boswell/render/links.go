package render

import (
	"regexp"
	"strings"

	"github.com/charmbracelet/x/ansi"
)

// LinkSpan marks bytes [start, end) of a row as a web link.
type LinkSpan struct {
	Start, End int
	Url        string
}

var linkRE = regexp.MustCompile("https?://[^\\s<>\"'`\\x00-\\x1f]+")

// FindLinks lists the http and https links in a row of text. Trailing
// punctuation that belongs to the sentence rather than the link is left
// out, and so is a closing bracket with no opening one inside the link.
func FindLinks(text string) []LinkSpan {
	if !strings.Contains(text, "://") {
		return nil
	}
	var out []LinkSpan
	for _, loc := range linkRE.FindAllStringIndex(text, -1) {
		start, end := loc[0], loc[1]
		for end > start {
			c := text[end-1]
			switch {
			case strings.IndexByte(".,;:!?", c) >= 0:
			case c == ')' && !strings.Contains(text[start:end], "("):
			case c == ']' && !strings.Contains(text[start:end], "["):
			case c == '}' && !strings.Contains(text[start:end], "{"):
			default:
				goto done
			}
			end--
		}
	done:
		if end-start > len("https://") {
			out = append(out, LinkSpan{start, end, text[start:end]})
		}
	}
	return out
}

// LinkAt is the index of the link covering screen column col of text, or -1.
func LinkAt(text string, links []LinkSpan, col int) int {
	if col < 0 {
		return -1
	}
	at, w := 0, 0
	for i, r := range text {
		rw := ansi.StringWidth(string(r))
		if col < w+rw {
			at = i
			break
		}
		w += rw
		at = len(text)
	}
	for k, l := range links {
		if at >= l.Start && at < l.End {
			return k
		}
	}
	return -1
}
