package main

import (
	"context"
	"fmt"
	"sort"
	"strings"
	"time"
	"unicode/utf8"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
)

const (
	reset  = "\x1b[0m"
	dim    = "\x1b[90m"
	red    = "\x1b[31m"
	cyan   = "\x1b[36m"
	yellow = "\x1b[33m"
	found  = "\x1b[1;33m"
)

var statusColors = map[string]string{"blocked": red, "error": red, "done": "\x1b[32m", "working": yellow, "idle": dim}

const prompt = "Go to: "

// wideEnough is the width from which the preview goes beside the list.
const wideEnough = 120

// early is how long after the start a newline counts as Return. The terminal
// turns a Return that was pressed before the program ran into a newline.
const early = 500 * time.Millisecond

type (
	foundMsg    Machine
	hostsMsg    []string
	hostDoneMsg struct {
		host string
		err  error
	}
	shownMsg struct{ err error }
)

type model struct {
	ctx     context.Context
	send    func(tea.Msg)
	started time.Time
	index   *Index
	dir     string          // the cache
	app     string          // the label of the Rex app to steer
	origin  *Pane           // where the picker was opened, for Escape
	from    string          // the host that has origin
	pending map[string]bool // hosts still answering, by label
	silent  map[string]bool // hosts that did not answer

	query   string
	terms   []string
	hits    []Hit
	cursor  int
	moved   bool // the person chose the highlighted row, so keep it there
	scroll  int  // first row shown
	preview int  // lines the preview is moved by
	leaving bool // a pane is being shown; nothing else counts
	problem string

	width, height int
}

func (m *model) Init() tea.Cmd {
	m.pending = map[string]bool{"": true}
	m.silent = map[string]bool{}
	return tea.Batch(m.collect(""), func() tea.Msg {
		labels, err := hosts(m.ctx)
		if err != nil {
			return hostDoneMsg{"other machines", err}
		}
		return hostsMsg(labels)
	})
}

func (m *model) collect(host string) tea.Cmd {
	return func() tea.Msg {
		err := collect(m.ctx, host, func(got Machine) {
			m.send(foundMsg(got))
		})
		return hostDoneMsg{host, err}
	}
}

func (m *model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.WindowSizeMsg:
		m.width, m.height = msg.Width, msg.Height
	case hostsMsg:
		var cmds []tea.Cmd
		for _, host := range msg {
			m.pending[host] = true
			cmds = append(cmds, m.collect(host))
		}
		if len(msg) == 0 {
			m.hostDone()
		}
		return m, tea.Batch(cmds...)
	case foundMsg:
		if !m.index.update(Machine(msg)) {
			return m, nil // the same machine under another label
		}
		_ = save(m.dir, "numbers", m.index.Numbers) // without a cache, the next start is slower
		m.search()
		if msg.HasText {
			return m, func() tea.Msg { _ = saveMachine(m.dir, Machine(msg)); return nil }
		}
	case hostDoneMsg:
		delete(m.pending, msg.host)
		if msg.err != nil {
			m.silent[(&Machine{Host: msg.host}).name()] = true
		}
		m.hostDone()
	case shownMsg:
		if msg.err == nil {
			return m, tea.Quit
		}
		m.leaving, m.problem = false, msg.err.Error()
	case tea.PasteMsg:
		m.setQuery(m.query + printable(msg.Content, false))
	case tea.KeyPressMsg:
		return m, m.key(msg)
	}
	return m, nil
}

func (m *model) hostDone() {
	if len(m.pending) > 0 {
		return
	}
	m.index.finish()
	// A machine can answer under one label and not under another.
	for i := range m.index.Machines {
		delete(m.silent, m.index.Machines[i].name())
	}
	m.search()
}

func (m *model) setQuery(q string) {
	m.query, m.terms = q, strings.Fields(fold(q))
	m.cursor, m.scroll, m.moved, m.problem = 0, 0, false, ""
	m.search()
}

// search lists the panes for the query as it is now. If the person has moved to
// a row, that pane stays under the highlight when other panes come and go.
func (m *model) search() {
	var chosen string
	if m.moved && m.cursor < len(m.hits) {
		chosen = m.hits[m.cursor].Block
	}
	m.hits = m.index.search(m.query)
	m.cursor = max(0, min(m.cursor, len(m.hits)-1))
	for i := range m.hits {
		if chosen != "" && m.hits[i].Block == chosen {
			hit := m.hits[i]
			rest := append(m.hits[:i:i], m.hits[i+1:]...)
			m.hits = append(rest[:m.cursor:m.cursor], append([]Hit{hit}, rest[m.cursor:]...)...)
			break
		}
	}
}

func (m *model) move(by int) {
	m.cursor = max(0, min(m.cursor+by, len(m.hits)-1))
	m.moved, m.preview, m.problem = true, 0, ""
}

func (m *model) key(key tea.KeyPressMsg) tea.Cmd {
	name := key.Keystroke()
	if name == "ctrl+j" && time.Since(m.started) < early {
		name = "enter"
	}
	switch name {
	case "esc", "ctrl+c", "ctrl+g":
		if m.leaving || m.origin == nil {
			return tea.Quit
		}
		// Rex does not focus the pane you came from when the picker closes.
		m.leaving = true
		return func() tea.Msg {
			_ = show(m.ctx, m.app, m.from, m.origin) // it may be gone; leave anyway
			return tea.Quit()
		}
	}
	if m.leaving {
		return nil
	}
	switch name {
	case "enter":
		if len(m.hits) == 0 {
			return nil
		}
		m.leaving, m.problem = true, ""
		pane, host := *m.hits[m.cursor].Pane, m.hits[m.cursor].Machine.Host
		return func() tea.Msg { return shownMsg{show(m.ctx, m.app, host, &pane)} }
	case "up", "ctrl+p", "ctrl+k":
		m.move(-1)
	case "down", "ctrl+n", "ctrl+j":
		m.move(1)
	case "pgup":
		m.move(-10)
	case "pgdown":
		m.move(10)
	case "shift+up":
		m.preview--
	case "shift+down":
		m.preview++
	case "backspace":
		if m.query != "" {
			_, size := utf8.DecodeLastRuneInString(m.query)
			m.setQuery(m.query[:len(m.query)-size])
		}
	case "ctrl+u":
		m.setQuery("")
	case "ctrl+w", "alt+backspace":
		q := strings.TrimRight(m.query, " ")
		m.setQuery(q[:strings.LastIndexByte(q, ' ')+1])
	default:
		if key.Text != "" {
			m.setQuery(m.query + printable(key.Text, false))
		}
	}
	return nil
}

// ---- drawing ----

func (m *model) View() tea.View {
	if m.width == 0 {
		return tea.View{AltScreen: true}
	}
	rows := m.height - 2
	var body []string
	if m.width >= wideEnough {
		left := m.width / 2
		list, preview := m.list(left, rows), m.previewLines(m.width-left-2, rows)
		for i := range rows {
			body = append(body, pad(list[i], left)+dim+"│ "+reset+preview[i])
		}
	} else {
		top := max(1, rows*3/5)
		body = append(m.list(m.width, top), dim+strings.Repeat("─", m.width)+reset)
		body = append(body, m.previewLines(m.width, max(0, rows-top-1))...)
	}

	count := fmt.Sprintf(" %d/%d", len(m.hits), m.total())
	typed := ansi.TruncateLeft(m.query, max(0, ansi.StringWidth(m.query)-(m.width-len(prompt)-len(count)-1)), "")
	line := prompt + typed
	if m.query == "" {
		line += dim + ansi.Truncate("number, title, or words on the screen", max(0, m.width-len(prompt)-len(count)), "") + reset
	}
	lines := append([]string{pad(line, m.width-len(count)) + dim + count + reset, m.note()}, body...)
	v := tea.NewView(strings.Join(lines[:min(len(lines), m.height)], "\n"))
	v.AltScreen = true
	v.Cursor = tea.NewCursor(len(prompt)+ansi.StringWidth(typed), 0)
	return v
}

func (m *model) total() int {
	n := 0
	for i := range m.index.Machines {
		n += len(m.index.Machines[i].Panes)
	}
	return n
}

// note is the rule under the prompt, with what the person should know in it.
func (m *model) note() string {
	text, color := "", dim
	switch {
	case m.problem != "":
		text, color = printable(m.problem, false), red
	case m.leaving:
		text = "going…"
	case len(m.pending) > 0:
		text = "updating…"
	case len(m.silent) > 0:
		text, color = "no answer from "+strings.Join(sorted(m.silent), ", "), yellow
	}
	if text != "" {
		text = ansi.Truncate("── "+text+" ", m.width, "…")
	}
	return color + text + dim + strings.Repeat("─", max(0, m.width-ansi.StringWidth(text))) + reset
}

func sorted(set map[string]bool) []string {
	var names []string
	for name := range set {
		names = append(names, name)
	}
	sort.Strings(names)
	return names
}

// list draws the rows around the highlighted one, as exactly height lines.
func (m *model) list(width, height int) []string {
	lines := func(i int) int {
		if m.hits[i].Line != "" {
			return 2
		}
		return 1
	}
	m.scroll = min(m.scroll, m.cursor)
	if len(m.hits) > 0 {
		used := 0
		for i := m.cursor; i >= m.scroll; i-- {
			if used += lines(i); used > height {
				m.scroll = min(i+1, m.cursor)
				break
			}
		}
	}
	var out []string
	for i := m.scroll; i < len(m.hits) && len(out) < height; i++ {
		out = append(out, m.row(i, width)...)
	}
	for len(out) < height {
		out = append(out, "")
	}
	return out[:height]
}

func (m *model) row(i, width int) []string {
	h := &m.hits[i]
	marks := h.Marks
	if marks == nil {
		marks = marksOf(h.heading(), m.terms)
	}
	edge, title := "  ", ""
	if i == m.cursor {
		edge, title = cyan+"▌ "+reset, "\x1b[1m"
	}
	status := ""
	if name := statusNames[h.Status]; name != "" {
		status = " " + statusColors[h.Status] + name + reset
	}
	split := utf8.RuneCountInString(h.title())
	row := edge + cyan + fmt.Sprintf("%3d", h.N) + reset + "  " +
		paint(h.title(), title, marks, 0) + status + paint("  "+h.place(), dim, marks, split)
	rows := []string{ansi.Truncate(row, width, "…") + reset}
	if h.Line != "" {
		rows = append(rows, ansi.Truncate(edge+dim+"   │ "+reset+snippet(h.Line, m.terms), width, "…")+reset)
	}
	return rows
}

// snippet is the part of a line around its first match.
func snippet(line string, terms []string) string {
	line = strings.TrimSpace(line)
	marks := marksOf(line, terms)
	runes := []rune(line)
	first := len(runes)
	for i := range marks {
		first = min(first, i)
	}
	if first == len(runes) || first <= 40 {
		return paint(line, "", marks, 0)
	}
	return "…" + paint(string(runes[first-25:]), "", marks, first-25)
}

// paint colors s, with the marked characters standing out. marks counts from
// skip characters before s.
func paint(s, base string, marks map[int]bool, skip int) string {
	var b strings.Builder
	b.WriteString(base)
	i, on := skip, false
	for _, r := range s {
		if marks[i] != on {
			on = !on
			b.WriteString(reset)
			if on {
				b.WriteString(found)
			} else {
				b.WriteString(base)
			}
		}
		b.WriteRune(r)
		i++
	}
	b.WriteString(reset)
	return b.String()
}

// previewLines shows the highlighted pane around its best line, or its end.
func (m *model) previewLines(width, height int) []string {
	out := make([]string, height)
	if len(m.hits) == 0 || height == 0 {
		return out
	}
	pane := m.hits[m.cursor].Pane
	terms := m.terms
	if len(terms) == 1 && isNumber(terms[0]) && m.hits[m.cursor].kind == byNumber {
		terms = nil
	}
	all := strings.Split(pane.Text, "\n")
	first := len(all) - height
	if score, line := bestLine(pane, terms); score > 0 {
		first = line - height/2
	}
	first = max(0, min(first+m.preview, len(all)-height))
	for i := range out {
		if first+i < len(all) {
			line := ansi.Truncate(all[first+i], width, "…")
			out[i] = paint(line, "", marksOf(line, terms), 0)
		}
	}
	return out
}

func pad(s string, width int) string {
	return s + strings.Repeat(" ", max(0, width-ansi.StringWidth(s)))
}
