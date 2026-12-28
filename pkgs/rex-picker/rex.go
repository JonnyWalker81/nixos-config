package main

import (
	"bufio"
	"bytes"
	"context"
	_ "embed"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"slices"
	"strings"
	"time"
)

var (
	//go:embed collect.lua
	collectLua string
	//go:embed go.lua
	goLua string
	//go:embed open.lua
	openLua string
)

// A machine that has not answered in full by then is left out.
const collectTimeout = 20 * time.Second

// rexDo is a command that runs a Lua script on a host, or on this machine's
// server when host is empty.
func rexDo(ctx context.Context, host, script string, args map[string]string) *exec.Cmd {
	argv := []string{"--autostart=false"}
	if host != "" {
		argv = append(argv, "-S", host)
	}
	argv = append(argv, "do", "-e", script)
	if args != nil {
		encoded, _ := json.Marshal(args) // strings always encode
		argv = append(argv, "--args", string(encoded))
	}
	rex := os.Getenv("REX_PICKER_REX")
	if rex == "" {
		rex = "rex"
	}
	cmd := exec.CommandContext(ctx, rex, argv...)
	// A host reached over ssh has a child that can hold the pipes open.
	cmd.WaitDelay = time.Second
	return cmd
}

func run(cmd *exec.Cmd) ([]byte, error) {
	var stderr bytes.Buffer
	cmd.Stderr = &stderr
	out, err := cmd.Output()
	if message := strings.TrimPrefix(strings.TrimSpace(stderr.String()), "Error: "); err != nil && message != "" {
		err = errors.New(message)
	}
	return out, err
}

// hosts lists the labels of the other machines.
func hosts(ctx context.Context) ([]string, error) {
	out, err := run(rexDo(ctx, "", `return table.concat(rex.servers(), "\n")`, nil))
	if err != nil {
		return nil, err
	}
	var joined string
	if err := json.Unmarshal(out, &joined); err != nil {
		return nil, fmt.Errorf("the host list: %w", err)
	}
	if joined == "" {
		return nil, nil
	}
	return strings.Split(joined, "\n"), nil
}

// show brings a pane to the front in the app labelled app.
func show(ctx context.Context, app, host string, p *Pane) error {
	_, err := run(rexDo(ctx, host, goLua, map[string]string{
		"app": app, "session": p.Session, "block": p.Block, "window": p.Window,
	}))
	return err
}

// collect reads one machine. It calls found when the panes are known, with the
// text missing, and again when it has read their text.
func collect(ctx context.Context, host string, found func(Machine)) error {
	ctx, cancel := context.WithTimeout(ctx, collectTimeout)
	defer cancel()
	cmd := rexDo(ctx, host, collectLua, nil)
	var stderr bytes.Buffer
	cmd.Stderr = &stderr
	out, err := cmd.StdoutPipe()
	if err != nil {
		return err
	}
	if err := cmd.Start(); err != nil {
		return err
	}
	readErr := readMachine(out, host, found)
	if err := cmd.Wait(); err != nil {
		if message := strings.TrimSpace(stderr.String()); message != "" {
			return errors.New(strings.TrimPrefix(message, "Error: "))
		}
		return err
	}
	return readErr
}

func readMachine(r io.Reader, host string, found func(Machine)) error {
	m := Machine{Host: host}
	at := map[string]int{}
	in := json.NewDecoder(bufio.NewReaderSize(r, 1<<16))
	for {
		var line struct {
			Machine string
			Pane    *Pane
			Listed  bool
			Block   string
			Text    string
			Done    bool
		}
		if err := in.Decode(&line); err != nil {
			return fmt.Errorf("the reply ended early: %w", err)
		}
		switch {
		case line.Machine != "":
			m.ID = line.Machine
		case line.Pane != nil:
			at[line.Pane.Block] = len(m.Panes)
			m.Panes = append(m.Panes, line.Pane.clean())
		case line.Listed:
			listed := m
			listed.Panes = slices.Clone(m.Panes) // the caller may change its list
			found(listed)
		case line.Block != "":
			if i, ok := at[line.Block]; ok {
				m.Panes[i].setText(line.Text)
			}
		case line.Done:
			m.HasText = true
			found(m)
			return nil
		}
	}
}
