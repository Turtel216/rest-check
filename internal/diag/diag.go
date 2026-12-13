package diag

import (
	"slices"

	"github.com/Turtel216/rest-check/internal/source"
)

// Severity classifies a Diagnostic.
type Severity uint8

// Severities, from most to least severe.
const (
	Error Severity = iota
	Warning
	Note
)

// String returns the lowercase name used in rendered output.
func (s Severity) String() string {
	switch s {
	case Error:
		return "error"
	case Warning:
		return "warning"
	case Note:
		return "note"
	default:
		return "unknown"
	}
}

// Diagnostic is an error, warning or note about the input.
//
// Code is empty for problems that are not tied to the DSL, such as usage
// errors, the renderer then prints only the severity and the message.
// Messages start lowercase, have no trailing period, and never contain
// resolved secret values.
type Diagnostic struct {
	Severity Severity
	Code     string // for example "E0103" is empty for usage errors
	Span     source.Span
	Message  string
	Label    string // text under the caret
	Help     string // optional actionable hint
	Related  []Related
}

// Related is a secondary span that helps explain a Diagnostic.
type Related struct {
	Span    source.Span
	Message string
}

// Blocks reports whether d stops the run before any request is sent. Errors
// always block; warnings block only under --strict.
func (d Diagnostic) Blocks(strict bool) bool {
	return d.Severity == Error || (strict && d.Severity == Warning)
}

// CountBlocking returns how many diagnostics in ds block the run.
func CountBlocking(ds []Diagnostic, strict bool) int {
	n := 0
	for i := range ds {
		if ds[i].Blocks(strict) {
			n++
		}
	}
	return n
}

// HasErrors reports whether any diagnostic in ds blocks the run.
func HasErrors(ds []Diagnostic, strict bool) bool {
	return slices.ContainsFunc(ds, func(d Diagnostic) bool { return d.Blocks(strict) })
}

// CountSeverity returns how many diagnostics in ds have severity s.
func CountSeverity(ds []Diagnostic, s Severity) int {
	n := 0
	for i := range ds {
		if ds[i].Severity == s {
			n++
		}
	}
	return n
}

// Sort orders ds by file and then by position, keeping the original order
// for diagnostics at the same position, so output is deterministic.
func Sort(ds []Diagnostic) {
	slices.SortStableFunc(ds, func(a, b Diagnostic) int {
		return a.Span.Start.Compare(b.Span.Start)
	})
}
