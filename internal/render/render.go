package render

import (
	"bufio"
	"fmt"
	"io"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/model"
	"github.com/Turtel216/rest-check/internal/source"
)

// Renderer owns the terminal for one run. It is not safe for concurrent use:
// exactly one goroutine renders.
//
// Output is buffered and written when Finish is called. Write errors are
// deliberately ignored: there is nowhere left to report them, and the exit
// code must still reflect the test results.
type Renderer struct {
	out, errOut      *bufio.Writer
	errors, warnings int
	files            map[string]bool
}

// New returns a Renderer that writes results to stdout and diagnostics to
// stderr.
func New(stdout, stderr io.Writer) *Renderer {
	return &Renderer{
		out:    bufio.NewWriter(stdout),
		errOut: bufio.NewWriter(stderr),
		files:  make(map[string]bool),
	}
}

// source lines quoted in snippets; it may be nil.
func (r *Renderer) Diagnostics(ds []diag.Diagnostic, src *source.Set) {
	sorted := append([]diag.Diagnostic(nil), ds...)
	diag.Sort(sorted)
	for i := range sorted {
		d := &sorted[i]
		WriteDiagnostic(r.errOut, d, src)
		switch d.Severity {
		case diag.Error:
			r.errors++
		case diag.Warning:
			r.warnings++
		}
		if f := d.Span.Start.File; f != "" {
			r.files[f] = true
		}
	}
}

// Aborted prints the closing line of a run that stopped in Phase 1.
func (r *Renderer) Aborted(strict bool) {
	msg := fmt.Sprintf("aborting, %s and %s", count(r.errors, "error"), count(r.warnings, "warning"))
	if n := len(r.files); n > 0 {
		msg += " in " + count(n, "file")
	}
	if strict && r.warnings > 0 {
		msg += " (warnings are errors under --strict)"
	}
	fmt.Fprintf(r.errOut, "error: %s — no requests were sent\n", msg)
}

// Checked prints the result of the check command when no diagnostic
// blocked: how many files were checked and how many warnings they produced.
func (r *Renderer) Checked(files int) {
	fmt.Fprintf(r.out, "checked %s · %s · %s\n", count(files, "file"), count(r.errors, "error"), count(r.warnings, "warning"))
}

// Finish flushes all output and returns s unchanged, so callers can end a
// run with return r.Finish(summary).
func (r *Renderer) Finish(s model.Summary) model.Summary {
	_ = r.out.Flush()
	_ = r.errOut.Flush()
	return s
}

// count formats n with word, pluralized with a trailing s.
func count(n int, word string) string {
	if n != 1 {
		word += "s"
	}
	return fmt.Sprintf("%d %s", n, word)
}
