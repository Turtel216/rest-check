package render

import (
	"bufio"
	"fmt"
	"io"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/model"
)

// Renderer owns the terminal for one run. It is not safe for concurrent use:
// exactly one goroutine renders.
//
// Output is buffered and written when Finish is called. Write errors are
// deliberately ignored: there is nowhere left to report them, and the exit
// code must still reflect the test results.
type Renderer struct {
	out, errOut *bufio.Writer
}

// New returns a Renderer that writes results to stdout and diagnostics to
// stderr.
func New(stdout, stderr io.Writer) *Renderer {
	return &Renderer{out: bufio.NewWriter(stdout), errOut: bufio.NewWriter(stderr)}
}

// Diagnostics prints ds to stderr, sorted by position.
func (r *Renderer) Diagnostics(ds []diag.Diagnostic) {
	sorted := append([]diag.Diagnostic(nil), ds...)
	diag.Sort(sorted)
	for i := range sorted {
		writeDiagnostic(r.errOut, &sorted[i])
	}
}

// Finish flushes all output and returns s unchanged, so callers can end a
// run with return r.Finish(summary).
func (r *Renderer) Finish(s model.Summary) model.Summary {
	_ = r.out.Flush()
	_ = r.errOut.Flush()
	return s
}

// writeDiagnostic prints one diagnostic in the compiler-like .
// Source snippets are added together with the source index.
func writeDiagnostic(w io.Writer, d *diag.Diagnostic) {
	if d.Code != "" {
		fmt.Fprintf(w, "%s[%s]: %s\n", d.Severity, d.Code, d.Message)
	} else {
		fmt.Fprintf(w, "%s: %s\n", d.Severity, d.Message)
	}
	if pos := d.Span.Start.String(); pos != "" {
		fmt.Fprintf(w, " --> %s\n", pos)
	}
	if d.Help != "" {
		fmt.Fprintf(w, "  = help: %s\n", d.Help)
	}
}
