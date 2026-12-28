// Rex-picker finds any pane on every Rex machine by number, title or the text
// on it, and goes there. See README.md.
package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/user"
	"strings"
	"sync"
	"time"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/term"
)

const usage = `usage:
  rex-picker open CLIENT SERVER SESSION BLOCK   open the picker in Rex (the rexpicker action runs this)
  rex-picker ui [APP [SERVER SESSION BLOCK]]    run the picker in this terminal
  rex-picker list [QUERY]                       print the panes that fit`

func main() {
	addPath()
	args := append(os.Args[1:], "", "", "", "", "", "")
	var err error
	switch args[0] {
	case "open":
		err = open(args[1], args[2], args[3], args[4])
	case "ui":
		err = ui(args[1], args[2], args[3], args[4])
	case "list":
		err = list(strings.Join(os.Args[2:], " "))
	default:
		err = errors.New(usage)
	}
	if err != nil {
		fmt.Fprintln(os.Stderr, "rex-picker:", err)
		os.Exit(1)
	}
}

// addPath adds the places rex and ssh can be: Rex starts programs with a bare PATH.
func addPath() {
	home := os.Getenv("HOME")
	if home == "" {
		if u, err := user.Current(); err == nil {
			home = u.HomeDir
		}
	}
	os.Setenv("PATH", strings.Join([]string{
		home + "/.local/bin", home + "/.nix-profile/bin", "/run/current-system/sw/bin",
		"/opt/homebrew/bin", "/usr/local/bin", "/usr/bin", "/bin", os.Getenv("PATH"),
	}, ":"))
}

func open(client, server, session, block string) error {
	self, err := os.Executable()
	if err != nil {
		return err
	}
	_, err = run(rexDo(context.Background(), "", openLua, map[string]string{
		"bin": self, "client": client, "server": server, "session": session, "block": block,
	}))
	return err
}

func ui(app, server, session, block string) error {
	// Keys can come before the screen is up. Raw mode keeps Return a Return.
	if state, err := term.MakeRaw(os.Stdin.Fd()); err == nil {
		defer term.Restore(os.Stdin.Fd(), state)
	}
	dir, err := cacheDir()
	if err != nil {
		return err
	}
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	m := &model{ctx: ctx, started: time.Now(), index: loadIndex(dir), dir: dir, app: app, from: server}
	if block != "" {
		m.origin = &Pane{Session: session, Block: block}
	}
	m.search()
	p := tea.NewProgram(m)
	m.send = p.Send
	_, err = p.Run()
	return err
}

func list(query string) error {
	ctx := context.Background()
	labels, err := hosts(ctx)
	if err != nil {
		return err
	}
	x := newIndex()
	if dir, err := cacheDir(); err == nil {
		x.Numbers = loadIndex(dir).Numbers
	}
	var lock sync.Mutex
	var wait sync.WaitGroup
	for _, host := range append([]string{""}, labels...) {
		wait.Go(func() {
			err := collect(ctx, host, func(m Machine) {
				lock.Lock()
				defer lock.Unlock()
				x.update(m)
			})
			if err != nil {
				fmt.Fprintf(os.Stderr, "rex-picker: %s: %v\n", (&Machine{Host: host}).name(), err)
			}
		})
	}
	wait.Wait()
	x.finish()
	for _, h := range x.search(query) {
		fmt.Printf("%d\t%s\t%s\t%s\t%s\n", h.N, h.title(), h.place(), h.Block, strings.TrimSpace(h.Line))
	}
	return nil
}
