package render

import (
	"regexp"
	"strings"
)

type Attr uint8

const (
	AttrBold Attr = 1 << iota
	AttrCode
	AttrLink // a web link
	AttrHot  // the link under the mouse
)

// Span marks bytes [start, end) of a line as bold or inline code.
type Span struct {
	Start, End int
	Attr       Attr
}

// inline strips **bold** and `code` markers from one line of text and
// returns the plain text with spans for what the markers covered. A marker
// with no partner is left as written.
func inline(s string) (string, []Span) {
	if !strings.ContainsAny(s, "*`") {
		return s, nil
	}
	var b strings.Builder
	var spans []Span
	for i := 0; i < len(s); {
		switch {
		case s[i] == '`':
			if end := strings.IndexByte(s[i+1:], '`'); end > 0 {
				start := b.Len()
				b.WriteString(s[i+1 : i+1+end])
				spans = append(spans, Span{start, b.Len(), AttrCode})
				i += end + 2
				continue
			}
		case strings.HasPrefix(s[i:], "**"):
			if end := strings.Index(s[i+2:], "**"); end > 0 {
				start := b.Len()
				b.WriteString(s[i+2 : i+2+end])
				spans = append(spans, Span{start, b.Len(), AttrBold})
				i += end + 4
				continue
			}
		}
		b.WriteByte(s[i])
		i++
	}
	return b.String(), spans
}

var (
	headingRE = regexp.MustCompile(`^#{1,6}\s+`)
	bulletRE  = regexp.MustCompile(`^(\s*)([-*+]|\d+[.)])\s+`)
)

// mdLine is one wrapped line of rendered markdown.
type mdLine struct {
	text  string
	kind  LineKind
	spans []Span
}

// markdown lays agent text out for a width: headings bold, bullets with a
// hanging indent, fenced code dimmed and left alone, **bold** and `code`
// styled with their markers removed.
func markdown(text string, width int) []mdLine {
	var out []mdLine
	inFence := false
	for _, src := range strings.Split(strings.TrimRight(text, "\n"), "\n") {
		src = strings.TrimRight(src, " \t\r")
		if strings.HasPrefix(strings.TrimSpace(src), "```") {
			inFence = !inFence
			continue
		}
		if inFence {
			for _, l := range wrap(src, width) {
				out = append(out, mdLine{text: l, kind: LineCode})
			}
			continue
		}
		body, prefix, bold := src, "", false
		if loc := headingRE.FindStringIndex(src); loc != nil {
			body, bold = src[loc[1]:], true
		} else if m := bulletRE.FindStringSubmatch(src); m != nil {
			marker := m[2]
			if marker == "*" || marker == "+" {
				marker = "-"
			}
			prefix = m[1] + marker + " "
			body = src[len(m[0]):]
		}
		// Style first, then wrap the plain text, so a **bold** or `code`
		// run that crosses a row break is still styled on both rows.
		plain, spans := inline(sanitize(body))
		for n, sg := range wrapWords(plain, max(10, width-len(prefix))) {
			lead := prefix
			if n > 0 {
				lead = strings.Repeat(" ", len(prefix))
			}
			var rowSpans []Span
			if bold {
				rowSpans = []Span{{0, len(lead) + len(sg.text), AttrBold}}
			}
			for _, sp := range spans {
				from, to := max(sp.Start, sg.off), min(sp.End, sg.off+len(sg.text))
				if from < to && !bold {
					rowSpans = append(rowSpans, Span{from - sg.off + len(lead), to - sg.off + len(lead), sp.Attr})
				}
			}
			out = append(out, mdLine{text: lead + sg.text, kind: LineText, spans: rowSpans})
		}
	}
	return out
}
