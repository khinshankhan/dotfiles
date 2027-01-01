// Package render lays a session's messages out as rows of text: markdown,
// word wrapping, folded tool-call runs, links and search highlights. It
// knows nothing about terminals or key presses, so the interactive viewer
// and the plain-text output share it.
package render
