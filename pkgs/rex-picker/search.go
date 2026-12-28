package main

import (
	"sort"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/junegunn/fzf/src/algo"
	"github.com/junegunn/fzf/src/util"
)

// The kinds of match, best first.
const (
	byNumber = iota
	byTitle
	byText
	byFuzzyTitle
)

// Hit is a pane that fits the query.
type Hit struct {
	*Pane
	N       int
	Machine *Machine
	Line    string       // the line that matched, if it is the text that did
	Marks   map[int]bool // characters of heading() that a fuzzy match used

	kind, score int
}

var statusNames = map[string]string{
	"blocked": "needs you", "error": "failed", "done": "done", "working": "working", "idle": "idle",
}

func (h *Hit) title() string {
	if h.TabName != "" && h.TabName != h.Title {
		return h.TabName + ": " + h.Title
	}
	return h.Title
}

func (h *Hit) place() string {
	parts := []string{h.Machine.name(), h.SessionName + " #" + strconv.Itoa(h.Tab)}
	for _, s := range []string{h.Program, h.Dir} {
		if s != "" {
			parts = append(parts, s)
		}
	}
	return strings.Join(parts, " · ")
}

// heading is what a title match looks at: the title, two spaces and the place.
func (h *Hit) heading() string { return h.title() + "  " + h.place() }

func isWord(r rune) bool { return r == '_' || unicode.IsLetter(r) || unicode.IsDigit(r) }

// wordAt reports whether s[at:at+n] starts a word, and whether it is a whole one.
func wordAt(s string, at, n int) (starts, whole bool) {
	before, _ := utf8.DecodeLastRuneInString(s[:at])
	after, _ := utf8.DecodeRuneInString(s[at+n:])
	starts = !isWord(before)
	return starts, starts && !isWord(after)
}

func startsWord(s, term string) bool {
	for at := 0; ; {
		i := strings.Index(s[at:], term)
		if i < 0 {
			return false
		}
		if starts, _ := wordAt(s, at+i, len(term)); starts {
			return true
		}
		at += i + len(term)
	}
}

// bestLine finds the line of a pane's text with the most terms, whole words
// first, and the most recent of those. The score is 0 if there is none.
func bestLine(p *Pane, terms []string) (score, line int) {
	from := -1
	for _, term := range terms {
		end := len(p.folded)
		for range 50 { // a common word is on many lines; the newest are enough
			at := strings.LastIndex(p.folded[:end], term)
			if at < 0 {
				break
			}
			start := strings.LastIndexByte(p.folded[:at], '\n') + 1
			stop := len(p.folded)
			if i := strings.IndexByte(p.folded[at:], '\n'); i >= 0 {
				stop = at + i
			}
			if s := lineScore(p.folded[start:stop], terms); s > score || s == score && start > from {
				score, from = s, start
			}
			if score == 3*len(terms) || start == 0 {
				break
			}
			end = start - 1
		}
	}
	if score == 0 {
		return 0, 0
	}
	return score, strings.Count(p.folded[:from], "\n")
}

func lineScore(line string, terms []string) int {
	score := 0
	for _, term := range terms {
		i := strings.Index(line, term)
		if i < 0 {
			continue
		}
		score += 2
		if _, whole := wordAt(line, i, len(term)); whole {
			score++
		}
	}
	return score
}

func nthLine(text string, n int) string {
	for ; n > 0; n-- {
		text = text[strings.IndexByte(text, '\n')+1:]
	}
	line, _, _ := strings.Cut(text, "\n")
	return line
}

func isNumber(s string) bool {
	return s != "" && strings.Trim(s, "0123456789") == ""
}

// search returns the panes that fit the query, best first: by number, by words
// in the title, by words in the text, then by a loose match of the title. An
// empty query gives every pane in order.
func (x *Index) search(query string) []Hit {
	terms := strings.Fields(fold(query))
	var hits []Hit
	for i := range x.Machines {
		m := &x.Machines[i]
		for j := range m.Panes {
			h := Hit{Pane: &m.Panes[j], Machine: m, N: x.Numbers[m.Panes[j].Block].N}
			if len(terms) == 0 || h.match(terms) {
				hits = append(hits, h)
			}
		}
	}
	if len(terms) > 0 {
		sort.SliceStable(hits, func(i, j int) bool {
			a, b := &hits[i], &hits[j]
			switch {
			case a.kind != b.kind:
				return a.kind < b.kind
			case a.score != b.score:
				return a.score > b.score
			}
			return a.N < b.N
		})
	}
	return hits
}

func (h *Hit) match(terms []string) bool {
	if len(terms) == 1 && isNumber(terms[0]) && strings.HasPrefix(strconv.Itoa(h.N), terms[0]) {
		h.kind, h.score = byNumber, -h.N
		return true
	}
	about := fold(h.heading() + "  " + statusNames[h.Status])
	var missing []string
	long := false
	for _, term := range terms {
		if !strings.Contains(about, term) {
			missing = append(missing, term)
			long = long || utf8.RuneCountInString(term) > 1
		}
	}
	if len(missing) == 0 {
		h.kind = byTitle
		for _, term := range terms {
			if startsWord(about, term) {
				h.score++
			}
		}
		return true
	}
	if long && containsAll(h.folded, missing) { // one letter alone is in every text
		var line int
		h.kind = byText
		h.score, line = bestLine(h.Pane, missing)
		h.Line = nthLine(h.Text, line)
		return true
	}
	return h.fuzzy(terms)
}

func containsAll(s string, terms []string) bool {
	for _, term := range terms {
		if !strings.Contains(s, term) {
			return false
		}
	}
	return true
}

func init() { algo.Init("default") }

func (h *Hit) fuzzy(terms []string) bool {
	chars := util.ToChars([]byte(h.heading()))
	marks, score := map[int]bool{}, 0
	for _, term := range terms {
		r, at := algo.FuzzyMatchV2(false, true, true, &chars, []rune(term), true, nil)
		if r.Start < 0 {
			return false
		}
		score += r.Score
		if at != nil {
			for _, i := range *at {
				marks[i] = true
			}
		}
	}
	h.kind, h.score, h.Marks = byFuzzyTitle, score, marks
	return true
}

// marksOf finds every place the terms are at in s, counted in characters.
func marksOf(s string, terms []string) map[int]bool {
	folded := fold(s)
	marks := map[int]bool{}
	for _, term := range terms {
		width := utf8.RuneCountInString(term)
		for at := 0; ; {
			i := strings.Index(folded[at:], term)
			if i < 0 {
				break
			}
			first := utf8.RuneCountInString(folded[:at+i])
			for k := range width {
				marks[first+k] = true
			}
			at += i + len(term)
		}
	}
	return marks
}
