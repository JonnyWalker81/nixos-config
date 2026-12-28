package main

import (
	"encoding/gob"
	"os"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
	"unicode"
)

// Pane is one terminal, or another kind of block, in a tab.
type Pane struct {
	Block       string
	Session     string
	SessionName string `json:"session_name"`
	Window      string
	Tab         int
	TabName     string `json:"tab_name"`
	Title       string
	Program     string
	Status      string
	Dir         string
	Text        string `json:"-"`

	folded string // Text for searching, line for line the same
}

// Machine is what one Rex server has. Host is the label to reach it by, empty
// for this machine.
type Machine struct {
	ID      string
	Host    string
	Panes   []Pane
	HasText bool
}

// name is the first part of the host's label.
func (m *Machine) name() string {
	if m.Host == "" {
		return "mac"
	}
	name, _, _ := strings.Cut(m.Host, ".")
	return name
}

// fold makes text comparable without regard to case. It keeps the number of
// characters, so a position in one is a position in the other.
func fold(s string) string { return strings.Map(unicode.ToLower, s) }

// printable drops what could act on the terminal the picker draws on.
func printable(s string, keepNewlines bool) string {
	return strings.Map(func(r rune) rune {
		switch {
		case r == '\n' && keepNewlines:
			return r
		case r == '\t' || r == '\n':
			return ' '
		case unicode.IsControl(r):
			return -1
		}
		return r
	}, s)
}

func (p Pane) clean() Pane {
	for _, s := range []*string{&p.SessionName, &p.TabName, &p.Title, &p.Program, &p.Dir, &p.Status} {
		*s = printable(*s, false)
	}
	return p
}

func (p *Pane) setText(text string) {
	p.Text = printable(text, true)
	p.folded = fold(p.Text)
}

type number struct {
	N       int
	Machine string
}

// Index is every known pane and its number.
type Index struct {
	Machines []Machine // this machine first, then by label
	Numbers  map[string]number

	// The host that reported each machine in this refresh. One machine can be
	// listed under several labels.
	seen map[string]string
}

func newIndex() *Index {
	return &Index{Numbers: map[string]number{}, seen: map[string]string{}}
}

// update takes in a machine as a host reported it. It reports false if the
// machine is already known by another label.
func (x *Index) update(m Machine) bool {
	if host, ok := x.seen[m.ID]; ok && host != m.Host && m.Host != "" {
		return false
	}
	x.seen[m.ID] = m.Host
	if !m.HasText {
		// Until its text arrives, search the text from last time.
		old := map[string]*Pane{}
		if before := x.machine(m.ID); before != nil {
			for i := range before.Panes {
				old[before.Panes[i].Block] = &before.Panes[i]
			}
		}
		for i := range m.Panes {
			if p := old[m.Panes[i].Block]; p != nil {
				m.Panes[i].Text, m.Panes[i].folded = p.Text, p.folded
			}
		}
	}
	x.put(m)
	x.renumber()
	return true
}

func (x *Index) machine(id string) *Machine {
	for i := range x.Machines {
		if x.Machines[i].ID == id {
			return &x.Machines[i]
		}
	}
	return nil
}

func (x *Index) put(m Machine) {
	if old := x.machine(m.ID); old != nil {
		*old = m
	} else {
		x.Machines = append(x.Machines, m)
	}
	sort.SliceStable(x.Machines, func(i, j int) bool { return x.Machines[i].Host < x.Machines[j].Host })
}

// finish hides the machines that did not answer in this refresh. Their panes
// keep their numbers, because they may still be there.
func (x *Index) finish() {
	var kept []Machine
	for _, m := range x.Machines {
		if _, ok := x.seen[m.ID]; ok {
			kept = append(kept, m)
		}
	}
	x.Machines = kept
}

// renumber gives each new pane the lowest free number. A pane keeps its number
// until its machine answers without it.
func (x *Index) renumber() {
	next := map[string]number{}
	used := map[int]bool{}
	for block, n := range x.Numbers {
		if x.machine(n.Machine) == nil {
			next[block], used[n.N] = n, true
		}
	}
	var fresh []number
	var blocks []string
	for _, m := range x.Machines {
		for _, p := range m.Panes {
			if old, ok := x.Numbers[p.Block]; ok {
				next[p.Block], used[old.N] = number{old.N, m.ID}, true
			} else {
				fresh, blocks = append(fresh, number{Machine: m.ID}), append(blocks, p.Block)
			}
		}
	}
	n := 0
	for i, block := range blocks {
		for n++; used[n]; n++ {
		}
		next[block] = number{n, fresh[i].Machine}
	}
	x.Numbers = next
}

// ---- the cache: one file per machine, and one for the numbers ----

// Terminal text can hold secrets, so only this account may read the cache.
func cacheDir() (string, error) {
	dir := os.Getenv("REX_PICKER_DIR")
	if dir == "" {
		dir = filepath.Join(os.TempDir(), "rex-picker-"+uid())
	}
	if err := os.Mkdir(dir, 0o700); err != nil && !os.IsExist(err) {
		return "", err
	}
	return dir, checkPrivate(dir)
}

var plainID = regexp.MustCompile(`^[A-Za-z0-9-]+$`)

func save(dir, name string, value any) error {
	f, err := os.CreateTemp(dir, ".new-*") // mode 0600
	if err != nil {
		return err
	}
	defer os.Remove(f.Name())
	err = gob.NewEncoder(f).Encode(value)
	if closeErr := f.Close(); err == nil {
		err = closeErr
	}
	if err != nil {
		return err
	}
	return os.Rename(f.Name(), filepath.Join(dir, name))
}

func saveMachine(dir string, m Machine) error {
	if !plainID.MatchString(m.ID) {
		return nil // another machine chose this name; do not make a path of it
	}
	return save(dir, m.ID+".machine", m)
}

func load(path string, value any) error {
	f, err := os.Open(path)
	if err != nil {
		return err
	}
	defer f.Close()
	return gob.NewDecoder(f).Decode(value)
}

// loadIndex reads the cache. A file it cannot read only makes the start slower.
func loadIndex(dir string) *Index {
	x := newIndex()
	numbers := map[string]number{}
	if load(filepath.Join(dir, "numbers"), &numbers) == nil {
		x.Numbers = numbers
	}
	files, _ := filepath.Glob(filepath.Join(dir, "*.machine"))
	for _, file := range files {
		var m Machine
		if load(file, &m) != nil {
			continue
		}
		for i := range m.Panes {
			m.Panes[i].folded = fold(m.Panes[i].Text)
		}
		x.put(m)
	}
	x.renumber()
	return x
}
