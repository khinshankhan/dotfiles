package main

import (
	"crypto/sha1"
	"encoding/hex"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"strings"

	"github.com/khinshankhan/boswell/session"
)

// openImages writes a message's images to a temp directory and hands them
// to the system viewer. It returns how many it opened.
func openImages(imgs []session.Image) (int, error) {
	dir := filepath.Join(os.TempDir(), "boswell-images")
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return 0, err
	}
	opener := "xdg-open"
	if runtime.GOOS == "darwin" {
		opener = "open"
	}
	opened := 0
	for _, img := range imgs {
		if len(img.Data) == 0 {
			continue
		}
		sum := sha1.Sum(img.Data)
		path := filepath.Join(dir, hex.EncodeToString(sum[:6])+imageExt(img.MediaType))
		if err := os.WriteFile(path, img.Data, 0o600); err != nil {
			return opened, err
		}
		cmd := exec.Command(opener, path)
		if err := cmd.Start(); err != nil {
			return opened, err
		}
		go cmd.Wait()
		opened++
	}
	return opened, nil
}

func imageExt(mediaType string) string {
	switch strings.TrimPrefix(mediaType, "image/") {
	case "jpeg", "jpg":
		return ".jpg"
	case "gif":
		return ".gif"
	case "webp":
		return ".webp"
	}
	return ".png"
}

// imageLabel is the placeholder line shown where an image was attached.
func imageLabel(n int, img session.Image) string {
	kind := strings.TrimPrefix(img.MediaType, "image/")
	if kind == "" {
		kind = "image"
	}
	if len(img.Data) == 0 {
		return fmt.Sprintf("[image %d: %s, not stored in the log]", n, kind)
	}
	return fmt.Sprintf("[image %d: %s, %d KB]  (click or e to open)", n, kind, (len(img.Data)+1023)/1024)
}
