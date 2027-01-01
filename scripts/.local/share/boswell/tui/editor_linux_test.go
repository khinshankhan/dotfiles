package tui

import (
	"fmt"
	"os"
	"os/exec"
	"slices"
	"strings"
	"syscall"
	"testing"
	"unsafe"
)

// openTerminal is a new terminal for a program to run in.
func openTerminal(t *testing.T) *os.File {
	t.Helper()
	master, err := os.OpenFile("/dev/ptmx", os.O_RDWR|syscall.O_NOCTTY, 0)
	if err != nil {
		t.Skip("no terminals here: ", err)
	}
	t.Cleanup(func() { master.Close() })
	var unlock, n int32
	for _, c := range []struct {
		request uintptr
		arg     *int32
	}{{syscall.TIOCSPTLCK, &unlock}, {syscall.TIOCGPTN, &n}} {
		if _, _, errno := syscall.Syscall(syscall.SYS_IOCTL, master.Fd(), c.request, uintptr(unsafe.Pointer(c.arg))); errno != 0 {
			t.Fatal(errno)
		}
	}
	terminal, err := os.OpenFile(fmt.Sprintf("/dev/pts/%d", n), os.O_RDWR|syscall.O_NOCTTY, 0)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { terminal.Close() })
	return terminal
}

// Bubble Tea takes the terminal as the editor leaves it to be how the shell
// had it, so an editor that crashed in raw mode left the shell without echo.
func TestTheTerminalIsPutBackAfterTheEditor(t *testing.T) {
	terminal := openTerminal(t)
	t.Setenv("VISUAL", "stty raw -echo; exit 3; :")
	c := editorCommand("/tmp/unused")
	c.Stdin = terminal
	if err := c.Run(); err == nil || err.Error() != "exit status 3" {
		t.Errorf("error = %v, want exit status 3", err)
	}
	stty := exec.Command("stty", "-a")
	stty.Stdin = terminal
	out, err := stty.Output()
	if err != nil {
		t.Fatal(err)
	}
	modes := strings.Fields(string(out))
	for _, want := range []string{"icanon", "echo", "isig", "opost"} {
		if !slices.Contains(modes, want) {
			t.Errorf("%s is off after the editor", want)
		}
	}
}
