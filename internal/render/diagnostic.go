package render

import (
	"fmt"
	"io"
	"slices"
	"strconv"
	"strings"
	"unicode/utf8"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/source"
)

// tabWidth is the number of spaces a tab is expanded to in snippets
const tabWidth = 4

// WriteDiagnostic prints one diagnostic. When src holds the diagnostic's file
// the offending lines are quoted, with carets under the primary span and
// dashes under related spans in the same file. Related spans in other files,
// or in files src does not hold, are printed as notes.
func WriteDiagnostic(w io.Writer, d *diag.Diagnostic, src *source.Set) {
	if d.Code != "" {
		fmt.Fprintf(w, "%s[%s]: %s\n", d.Severity, d.Code, d.Message)
	} else {
		fmt.Fprintf(w, "%s: %s\n", d.Severity, d.Message)
	}

	start := d.Span.Start
	f := src.File(start.File)
	if f == nil || !start.IsValid() {
		if pos := start.String(); pos != "" {
			fmt.Fprintf(w, " --> %s\n", pos)
		}
		for _, r := range d.Related {
			writeRelatedNote(w, "", r)
		}
		if d.Help != "" {
			fmt.Fprintf(w, "  = help: %s\n", d.Help)
		}
		fmt.Fprintln(w)
		return
	}

	anns := []annotation{{span: d.Span, label: d.Label, primary: true}}
	var notes []diag.Related
	for _, r := range d.Related {
		if r.Span.Start.File == start.File && r.Span.Start.Line >= 1 && r.Span.Start.Line <= f.LineCount() {
			anns = append(anns, annotation{span: r.Span, label: r.Message})
		} else {
			notes = append(notes, r)
		}
	}
	slices.SortStableFunc(anns, func(a, b annotation) int { return a.span.Start.Line - b.span.Start.Line })
	gutter := 0
	for _, a := range anns {
		gutter = max(gutter, len(strconv.Itoa(a.span.Start.Line)))
	}
	pad := strings.Repeat(" ", gutter)

	fmt.Fprintf(w, "%s--> %s\n", pad, start)
	fmt.Fprintf(w, "%s |\n", pad)
	prev := 0
	for _, a := range anns {
		line := a.span.Start.Line
		if line > f.LineCount() {
			line = f.LineCount()
		}
		if line != prev {
			if prev != 0 && line > prev+1 {
				fmt.Fprintln(w, "...")
			}
			fmt.Fprintf(w, "%*d | %s\n", gutter, line, displayText(f.Line(line)))
			prev = line
		}
		writeMarker(w, pad, f.Line(line), line, a)
	}
	for _, r := range notes {
		writeRelatedNote(w, pad, r)
	}
	if d.Help != "" {
		fmt.Fprintf(w, "%s |\n", pad)
		fmt.Fprintf(w, "%s = help: %s\n", pad, d.Help)
	}
	fmt.Fprintln(w)
}

type annotation struct {
	span    source.Span
	label   string
	primary bool
}

// writeMarker prints the caret (primary) or dash (related) line under a
// quoted source line. Spans that continue past the line are marked to its
// end. Empty spans get a single marker.
func writeMarker(w io.Writer, pad, text string, line int, a annotation) {
	from := clamp(a.span.Start.Col-1, len(text))
	to := len(text)
	if a.span.End.File == a.span.Start.File && a.span.End.Line == line {
		to = clamp(a.span.End.Col-1, len(text))
	}
	to = max(to, from)
	width := max(1, displayWidth(text[from:to]))
	mark := "^"
	if !a.primary {
		mark = "-"
	}
	out := fmt.Sprintf("%s | %s%s", pad, strings.Repeat(" ", displayWidth(text[:from])), strings.Repeat(mark, width))
	if a.label != "" {
		out += " " + a.label
	}
	fmt.Fprintln(w, out)
}

func writeRelatedNote(w io.Writer, pad string, r diag.Related) {
	if pos := r.Span.Start.String(); pos != "" {
		fmt.Fprintf(w, "%s = note: %s (%s)\n", pad, r.Message, pos)
	} else {
		fmt.Fprintf(w, "%s = note: %s\n", pad, r.Message)
	}
}

func clamp(i, n int) int { return max(0, min(i, n)) }

// displayText makes a source line safe to print. Tabs become spaces and
// other control characters and invalid UTF-8 become U+FFFD.
func displayText(s string) string {
	var b strings.Builder
	for _, r := range s {
		switch {
		case r == '\t':
			b.WriteString(strings.Repeat(" ", tabWidth))
		case r < 0x20 || r == 0x7f:
			b.WriteRune(utf8.RuneError)
		default:
			b.WriteRune(r) // invalid UTF-8 already decodes to RuneError
		}
	}
	return b.String()
}

// displayWidth returns the number of columns displayText(s) occupies,
// counting one column per character.
func displayWidth(s string) int {
	n := 0
	for _, r := range s {
		if r == '\t' {
			n += tabWidth
		} else {
			n++
		}
	}
	return n
}
