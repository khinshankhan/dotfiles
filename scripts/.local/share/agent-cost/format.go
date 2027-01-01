package main

import (
	"encoding/json"
	"fmt"
	"io"
	"math"
	"regexp"
	"slices"
	"strings"
	"time"
)

func usd(n float64) string {
	if n == 0 || n >= 1 {
		return fmt.Sprintf("$%.2f", n)
	}
	return fmt.Sprintf("$%.3f", n)
}

func thousands(n float64) string {
	return fmt.Sprintf("%.0fk", math.Round(n/1000))
}

func percent(part, whole float64) string {
	if whole == 0 {
		return "-"
	}
	return fmt.Sprintf("%.0f%%", math.Round(100*part/whole))
}

func clock(t time.Time) string {
	return t.Local().Format("01-02 15:04")
}

func sum(ns []float64) float64 {
	var total float64
	for _, n := range ns {
		total += n
	}
	return total
}

func median(ns []float64) float64 {
	if len(ns) == 0 {
		return 0
	}
	ns = slices.Sorted(slices.Values(ns))
	mid := len(ns) / 2
	if len(ns)%2 == 1 {
		return ns[mid]
	}
	return (ns[mid-1] + ns[mid]) / 2
}

// table prints rows, the first being the header: words on the left of their
// column, numbers on the right.
func table(w io.Writer, rows [][]string) {
	widths := make([]int, len(rows[0]))
	for _, row := range rows {
		for i, cell := range row {
			widths[i] = max(widths[i], len(cell))
		}
	}
	for _, row := range rows {
		var line strings.Builder
		for i, cell := range row {
			pad := strings.Repeat(" ", widths[i]-len(cell))
			if i == 0 || slices.Contains([]string{"started by", "text", "project"}, rows[0][i]) {
				line.WriteString(cell + pad + "  ")
			} else {
				line.WriteString(pad + cell + "  ")
			}
		}
		fmt.Fprintln(w, strings.TrimRight(line.String(), " "))
	}
	fmt.Fprintln(w)
}

var tag = regexp.MustCompile(`</?[a-zA-Z][^<>]*>`)

// preview is the first few words of a message, in plain ASCII.
func preview(content json.RawMessage) string {
	var text string
	if json.Unmarshal(content, &text) != nil {
		var blocks []struct {
			Text string `json:"text"`
		}
		if json.Unmarshal(content, &blocks) != nil {
			return ""
		}
		for _, b := range blocks {
			text += b.Text + " "
		}
	}
	text = tag.ReplaceAllString(text[:min(400, len(text))], " ")
	text = strings.Join(strings.Fields(text), " ")
	text = strings.Map(func(r rune) rune {
		if r < ' ' || r > '~' {
			return '?'
		}
		return r
	}, text)
	return text[:min(40, len(text))]
}
