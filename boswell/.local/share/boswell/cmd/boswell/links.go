package main

import (
	"os/exec"
	"regexp"
	"runtime"
	"strings"

	"github.com/charmbracelet/x/ansi"
)

// linkSpan marks bytes [start, end) of a row as a web link.
type linkSpan struct {
	start, end int
	url        string
}

var linkRE = regexp.MustCompile("https?://[^\\s<>\"'`\\x00-\\x1f]+")

// findLinks lists the http and https links in a row of text. Trailing
// punctuation that belongs to the sentence rather than the link is left
// out, and so is a closing bracket with no opening one inside the link.
func findLinks(text string) []linkSpan {
	if !strings.Contains(text, "://") {
		return nil
	}
	var out []linkSpan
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
			out = append(out, linkSpan{start, end, text[start:end]})
		}
	}
	return out
}

// linkAt is the index of the link covering screen column col of text, or -1.
func linkAt(text string, links []linkSpan, col int) int {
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
		if at >= l.start && at < l.end {
			return k
		}
	}
	return -1
}

// openURL hands a link to the system browser. Only web links are opened.
func openURL(url string) error {
	if !strings.HasPrefix(url, "http://") && !strings.HasPrefix(url, "https://") {
		return nil
	}
	cmd := exec.Command(systemOpener(), url)
	if err := cmd.Start(); err != nil {
		return err
	}
	go cmd.Wait()
	return nil
}

func systemOpener() string {
	if runtime.GOOS == "darwin" {
		return "open"
	}
	return "xdg-open"
}
