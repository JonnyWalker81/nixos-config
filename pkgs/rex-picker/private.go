package main

import (
	"fmt"
	"os"
	"strconv"
	"syscall"
)

func uid() string { return strconv.Itoa(os.Getuid()) }

// checkPrivate refuses a cache directory that someone else made.
func checkPrivate(dir string) error {
	info, err := os.Lstat(dir)
	if err != nil {
		return err
	}
	owner, ok := info.Sys().(*syscall.Stat_t)
	if !info.IsDir() || !ok || int(owner.Uid) != os.Getuid() {
		return fmt.Errorf("%s is not a directory of this account", dir)
	}
	return os.Chmod(dir, 0o700)
}
