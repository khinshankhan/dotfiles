package main

import (
	"fmt"

	tea "charm.land/bubbletea/v2"
	"github.com/khinshankhan/boswell/session"
)

// viewerModel shows one session as a scrollable transcript.
type viewerModel struct {
	info  session.Info
	msgs  []session.Message
	disp  display
	lines []line
	top   int
	width int
}

func newViewer(info session.Info, msgs []session.Message, width int) viewerModel {
	v := viewerModel{info: info, msgs: msgs, width: width, disp: display{tools: toolsShort}}
	v.rebuild(-1)
	return v
}

// rebuild lays the transcript out again. anchor is the message to keep in
// view (a toggle or resize changes line counts); -1 keeps the top line.
func (v *viewerModel) rebuild(anchor int) {
	v.lines = buildLines(v.msgs, v.info.Source, v.disp, max(20, v.width))
	if anchor >= 0 {
		v.top = v.lineOfMessage(anchor)
	}
}

// lineOfMessage is the first line of message i, or of the next visible
// message after it.
func (v viewerModel) lineOfMessage(i int) int {
	for n, l := range v.lines {
		if l.msg >= i {
			return n
		}
	}
	return max(0, len(v.lines)-1)
}

// messageAtTop is the message under the top row of the screen.
func (v viewerModel) messageAtTop() int {
	for n := v.top; n < len(v.lines); n++ {
		if v.lines[n].msg >= 0 {
			return v.lines[n].msg
		}
	}
	return -1
}

func (v *viewerModel) clamp(height int) {
	v.top = max(0, min(v.top, len(v.lines)-height))
}

func (v *viewerModel) scroll(delta, height int) {
	v.top += delta
	v.clamp(height)
}

// jumpUser moves to the next (dir 1) or previous (dir -1) message the
// person typed, the quickest way through a long session.
func (v *viewerModel) jumpUser(dir, height int) {
	cur := v.messageAtTop()
	for n := v.top + dir; n >= 0 && n < len(v.lines); n += dir {
		l := v.lines[n]
		if l.kind == lineHeaderUser && l.msg != cur {
			v.top = n
			v.clamp(height)
			return
		}
	}
}

// update handles a key; it returns a status message for the footer.
func (v *viewerModel) update(msg tea.KeyPressMsg, height int) (status string, cmd tea.Cmd) {
	switch msg.String() {
	case "down", "j", "enter":
		v.scroll(1, height)
	case "up", "k":
		v.scroll(-1, height)
	case "pgdown", "space", "ctrl+f":
		v.scroll(height-1, height)
	case "pgup", "b", "ctrl+b":
		v.scroll(-(height - 1), height)
	case "ctrl+d", "d":
		v.scroll(height/2, height)
	case "ctrl+u", "u":
		v.scroll(-height/2, height)
	case "home", "g":
		v.top = 0
	case "end", "G":
		v.top = len(v.lines)
		v.clamp(height)
	case "]":
		v.jumpUser(1, height)
	case "[":
		v.jumpUser(-1, height)
	case "t":
		anchor := v.messageAtTop()
		v.disp.tools = (v.disp.tools + 1) % 3
		v.rebuild(anchor)
		v.clamp(height)
		return "tools: " + v.disp.tools.String(), nil
	case "T":
		anchor := v.messageAtTop()
		v.disp.thinking = !v.disp.thinking
		v.rebuild(anchor)
		v.clamp(height)
		return "thinking: " + onOff(v.disp.thinking), nil
	case "m":
		anchor := v.messageAtTop()
		v.disp.meta = !v.disp.meta
		v.rebuild(anchor)
		v.clamp(height)
		return "context: " + onOff(v.disp.meta), nil
	}
	return "", nil
}

func onOff(b bool) string {
	if b {
		return "shown"
	}
	return "hidden"
}

// viewLines draws height rows starting at the top line.
func (v viewerModel) viewLines(height int) []string {
	var out []string
	for n := v.top; n < len(v.lines) && len(out) < height; n++ {
		out = append(out, v.styleLine(v.lines[n]))
	}
	return out
}

func (v viewerModel) styleLine(l line) string {
	switch l.kind {
	case lineHeaderUser:
		return styleUser.Render(l.text)
	case lineHeaderAgent:
		return sourceStyle(v.info.Source).Bold(true).Render(l.text)
	case lineHeaderOther:
		return styleDim.Bold(true).Render(l.text)
	case lineThinking:
		return styleThinking.Render(l.text)
	case lineToolCall:
		return styleTool.Render(l.text)
	case lineToolOut:
		return styleToolOut.Render(l.text)
	case lineToolErr:
		return styleError.Render(l.text)
	case lineMeta:
		return styleMeta.Render(l.text)
	case lineFold:
		return styleFold.Render(l.text)
	}
	return l.text
}

func (v viewerModel) header() string {
	cwd := v.info.CWD
	return styleTitle.Render(v.info.Title) + "  " +
		sourceStyle(v.info.Source).Render(string(v.info.Source)) + " " + styleDim.Render(cwd)
}

func (v viewerModel) position(height int) string {
	if len(v.lines) <= height {
		return "all"
	}
	return fmt.Sprintf("%d%%", min(100, (v.top+height)*100/len(v.lines)))
}
