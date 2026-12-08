package main

import (
	"os"
	"strings"

	"charm.land/lipgloss/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/khinshankhan/boswell/session"
)

var (
	styleTitle    = lipgloss.NewStyle().Bold(true)
	styleDim      = lipgloss.NewStyle().Foreground(lipgloss.Color("244"))
	styleAccent   = lipgloss.NewStyle().Foreground(lipgloss.Color("141")).Bold(true)
	styleSelected = lipgloss.NewStyle().Bold(true)
	styleMatch    = lipgloss.NewStyle().Background(lipgloss.Color("178")).Foreground(lipgloss.Color("0"))
	styleMatchCur = lipgloss.NewStyle().Background(lipgloss.Color("208")).Foreground(lipgloss.Color("0")).Bold(true)
	styleStatus   = lipgloss.NewStyle().Foreground(lipgloss.Color("179"))
	styleError    = lipgloss.NewStyle().Foreground(lipgloss.Color("203"))

	styleLive = lipgloss.NewStyle().Foreground(lipgloss.Color("42"))
	styleBusy = lipgloss.NewStyle().Foreground(lipgloss.Color("214")).Bold(true)

	styleUser       = lipgloss.NewStyle().Foreground(lipgloss.Color("114")).Bold(true)
	styleThinking   = lipgloss.NewStyle().Foreground(lipgloss.Color("244")).Italic(true)
	styleTool       = lipgloss.NewStyle().Foreground(lipgloss.Color("110"))
	styleToolOut    = lipgloss.NewStyle().Foreground(lipgloss.Color("244"))
	styleMeta       = lipgloss.NewStyle().Foreground(lipgloss.Color("241"))
	styleRule       = lipgloss.NewStyle().Foreground(lipgloss.Color("238"))
	styleCode       = lipgloss.NewStyle().Foreground(lipgloss.Color("180"))
	styleCodeInline = lipgloss.NewStyle().Foreground(lipgloss.Color("180"))
	styleLink       = lipgloss.NewStyle().Foreground(lipgloss.Color("75"))
	styleLinkHot    = lipgloss.NewStyle().Foreground(lipgloss.Color("81")).Underline(true)
	styleFocus      = lipgloss.NewStyle().Reverse(true)
	styleGroup      = lipgloss.NewStyle().Foreground(lipgloss.Color("245"))
	styleGroupErr   = lipgloss.NewStyle().Foreground(lipgloss.Color("174"))
	styleFold       = lipgloss.NewStyle().Foreground(lipgloss.Color("241")).Italic(true)
)

// sourceStyle colors an agent's name so sessions are told apart at a glance.
func sourceStyle(src session.Source) lipgloss.Style {
	switch src {
	case session.Claude:
		return lipgloss.NewStyle().Foreground(lipgloss.Color("208"))
	case session.Codex:
		return lipgloss.NewStyle().Foreground(lipgloss.Color("42"))
	case session.Pi:
		return lipgloss.NewStyle().Foreground(lipgloss.Color("75"))
	case session.Agy:
		return lipgloss.NewStyle().Foreground(lipgloss.Color("141"))
	}
	return styleDim
}

// fit pads or truncates s to exactly w columns.
func fit(s string, w int) string {
	if w <= 0 {
		return ""
	}
	s = ansi.Truncate(s, w, "...")
	if pad := w - ansi.StringWidth(s); pad > 0 {
		s += spaces(pad)
	}
	return s
}

func spaces(n int) string {
	b := make([]byte, n)
	for i := range b {
		b[i] = ' '
	}
	return string(b)
}

// fitTail pads or truncates s to w columns, keeping the end: the last
// folders of a path say more than the first.
func fitTail(s string, w int) string {
	if w <= 0 {
		return ""
	}
	if ansi.StringWidth(s) > w {
		s = "..." + ansi.TruncateLeft(s, ansi.StringWidth(s)-(w-3), "")
	}
	if pad := w - ansi.StringWidth(s); pad > 0 {
		s += spaces(pad)
	}
	return s
}

// homeShort writes the home directory as ~.
func homeShort(path string) string {
	home, err := os.UserHomeDir()
	if err == nil && home != "" && strings.HasPrefix(path, home) {
		return "~" + strings.TrimPrefix(path, home)
	}
	return path
}
