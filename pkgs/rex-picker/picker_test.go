package main

import (
	"context"
	"strings"
	"testing"

	tea "charm.land/bubbletea/v2"
	"github.com/charmbracelet/x/ansi"
)

func pane(block, title, text string) Pane {
	p := Pane{Block: block, Session: "s-" + block, SessionName: "work", Tab: 1, Title: title, Program: "zsh"}
	p.setText(text)
	return p
}

func index(panes ...Pane) *Index {
	x := newIndex()
	x.update(Machine{ID: "here", Panes: panes, HasText: true})
	return x
}

func blocks(hits []Hit) string {
	var out []string
	for _, h := range hits {
		out = append(out, h.Block)
	}
	return strings.Join(out, " ")
}

func TestSearch(t *testing.T) {
	x := index(
		pane("a", "Build logs", "the invoice is late\nerror 7 in job"),
		pane("b", "Invoice work", "nothing"),
		pane("c", "Release 2 notes", "CAFÉ open\nready\n"),
		pane("d", "Komodo", strings.Repeat("0", 300)+" needle_far"),
	)
	for _, c := range []struct{ name, query, want string }{
		{"nothing typed lists all in order", "", "a b c d"},
		{"title before text", "invoice", "b a"},
		{"number before title", "2", "b c"},
		{"loose title", "bldlgs", "a"},
		{"a term in the title and one in the text", "build late", "a"},
		{"a one-digit word narrows a text search", "error 7", "a"},
		{"one letter is not searched in text", "q", ""},
		{"accents and case", "café", "c"},
		{"what fzf reads as an operator is plain text", "!zz", ""},
		{"program and session", "zsh work build", "a"},
	} {
		if got := blocks(x.search(c.query)); got != c.want {
			t.Errorf("%s: %q gave %q, want %q", c.name, c.query, got, c.want)
		}
	}
	if line := x.search("error 7")[0].Line; line != "error 7 in job" {
		t.Errorf("shown line is %q", line)
	}
	if got := ansi.Strip(snippet(x.search("needle_far")[0].Line, []string{"needle_far"})); len(got) > 60 || !strings.Contains(got, "needle_far") {
		t.Errorf("a match far along a line is cut to %q", got)
	}
}

func TestBestLinePrefersWholeWordsThenNewest(t *testing.T) {
	p := pane("a", "", "job one\njob two\njobs three")
	if _, line := bestLine(&p, []string{"job"}); line != 1 {
		t.Errorf("line %d, want 1", line)
	}
	first := pane("a", "", "topmost\nrest")
	if score, line := bestLine(&first, []string{"topmost"}); score == 0 || line != 0 {
		t.Errorf("a match on the first line: score %d, line %d", score, line)
	}
}

func TestNumbersLastAsLongAsPanes(t *testing.T) {
	x := index(pane("a", "", ""), pane("b", "", ""))
	x.update(Machine{ID: "far", Host: "far", Panes: []Pane{pane("f", "", "")}, HasText: true})

	// The next refresh: a is closed, c is new, and far does not answer.
	x.seen = map[string]string{}
	x.update(Machine{ID: "here", Panes: []Pane{pane("b", "", ""), pane("c", "", "")}, HasText: true})
	x.finish()
	x.renumber()
	if got := blocks(x.search("")); got != "b c" {
		t.Errorf("shown %q, want b c", got)
	}
	x.update(Machine{ID: "far", Host: "far", Panes: []Pane{pane("f", "", "")}, HasText: true})
	for block, want := range map[string]int{"b": 2, "c": 1, "f": 3} {
		if got := x.Numbers[block].N; got != want {
			t.Errorf("%s has number %d, want %d", block, got, want)
		}
	}
}

func TestOneMachineUnderTwoLabelsIsListedOnce(t *testing.T) {
	x := newIndex()
	x.update(Machine{ID: "m", Host: "far", Panes: []Pane{pane("a", "", "")}})
	if x.update(Machine{ID: "m", Host: "far.example.org", Panes: []Pane{pane("a", "", "")}}) {
		t.Error("the second label was taken")
	}
	if !x.update(Machine{ID: "m", Panes: []Pane{pane("a", "", "")}}) || x.Machines[0].Host != "" || len(x.Machines) != 1 {
		t.Error("this machine's own report has to win")
	}
}

func TestReadMachine(t *testing.T) {
	var got []Machine
	reply := `{"machine":"m"}
{"pane":{"block":"a","title":"x\u001b]0;evil\u0007\ty","tab_name":"T"}}
{"listed":true}
{"block":"a","text":"one\n\u001b[31mtwo"}
`
	err := readMachine(strings.NewReader(reply), "far", func(m Machine) { got = append(got, m) })
	if err == nil {
		t.Error("a reply that stops early has to be an error")
	}
	if len(got) != 1 || got[0].Panes[0].Title != "x]0;evil y" || got[0].Panes[0].Text != "" {
		t.Fatalf("got %+v", got)
	}
	if err := readMachine(strings.NewReader(reply+`{"done":true}`), "far", func(m Machine) { got = append(got, m) }); err != nil {
		t.Fatal(err)
	}
	if last := got[len(got)-1]; !last.HasText || last.Panes[0].Text != "one\n[31mtwo" {
		t.Errorf("got %+v", last)
	}
}

func TestCacheRoundTrip(t *testing.T) {
	t.Setenv("REX_PICKER_DIR", t.TempDir())
	dir, err := cacheDir()
	if err != nil {
		t.Fatal(err)
	}
	x := index(pane("a", "One", "words here"))
	if err := saveMachine(dir, x.Machines[0]); err != nil {
		t.Fatal(err)
	}
	if err := save(dir, "numbers", map[string]number{"a": {7, "here"}}); err != nil {
		t.Fatal(err)
	}
	if err := saveMachine(dir, Machine{ID: "../escape"}); err != nil {
		t.Fatal(err)
	}
	hits := loadIndex(dir).search("words")
	if len(hits) != 1 || hits[0].N != 7 {
		t.Errorf("got %+v", hits)
	}
}

func screen(x *Index) *model {
	m := &model{ctx: context.Background(), index: x, width: 160, height: 20, pending: map[string]bool{}, silent: map[string]bool{}}
	m.search()
	return m
}

func typed(m *model, s string) {
	for _, r := range s {
		m.Update(tea.KeyPressMsg{Code: r, Text: string(r)})
	}
}

func TestRefreshWhileTyping(t *testing.T) {
	x := index(pane("a", "release 3 notes", ""), pane("b", "Second", ""))
	m := screen(x)
	typed(m, "3")
	if got := blocks(m.hits); got != "a" {
		t.Fatalf("before: %q", got)
	}
	// Pane 3 arrives. Nobody chose a row, so the best match is on top.
	x.seen = map[string]string{}
	x.update(Machine{ID: "here", Panes: []Pane{pane("a", "release 3 notes", ""), pane("b", "Second", ""), pane("c", "Third", "")}})
	m.search()
	if got := m.hits[m.cursor].Block; got != "c" {
		t.Errorf("highlighted %q, want c", got)
	}
}

func TestRefreshKeepsTheChosenRow(t *testing.T) {
	x := index(pane("b", "job b", ""), pane("c", "job c", ""))
	m := screen(x)
	typed(m, "job")
	m.Update(tea.KeyPressMsg{Code: tea.KeyDown})
	x.update(Machine{ID: "here", Panes: []Pane{pane("a", "job job", ""), pane("c", "job c", ""), pane("d", "job d", ""), pane("e", "job e", "")}})
	m.search()
	if m.cursor != 1 || m.hits[1].Block != "c" || len(m.hits) != 4 {
		t.Errorf("row %d of %q", m.cursor, blocks(m.hits))
	}
}

func TestViewFitsAnySize(t *testing.T) {
	m := screen(index(pane("a", strings.Repeat("wide 界 ", 60), strings.Repeat("text 界 ", 99)+"\nend"), pane("b", "B", "text")))
	typed(m, "text")
	for _, size := range [][2]int{{160, 40}, {80, 24}, {20, 6}, {5, 3}, {1, 1}} {
		m.width, m.height = size[0], size[1]
		lines := strings.Split(m.View().Content, "\n")
		if len(lines) > m.height {
			t.Errorf("%v: %d lines", size, len(lines))
		}
		for _, line := range lines {
			if w := ansi.StringWidth(line); w > m.width && m.width > 12 {
				t.Errorf("%v: a line is %d wide", size, w)
			}
		}
	}
}

func BenchmarkSearch(b *testing.B) {
	line := "lorem ipsum dolor sit amet consectetur 12345 build ok done\n"
	var panes []Pane
	for i := range 70 {
		panes = append(panes, pane(string(rune('A'+i)), "Pane title", strings.Repeat(line, 9000)))
	}
	x := index(panes...)
	for _, q := range []string{"build", "nowhere"} {
		b.Run(q, func(b *testing.B) {
			for b.Loop() {
				x.search(q)
			}
		})
	}
}
