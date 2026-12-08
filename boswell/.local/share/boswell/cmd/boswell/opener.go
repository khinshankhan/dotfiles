package main

import (
	"os/exec"
	"runtime"
	"strings"
)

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
