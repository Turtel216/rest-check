package render

import (
	"fmt"
	"io"
	"runtime"
)

// IssuesURL is where users report internal errors.
const IssuesURL = "https://github.com/Turtel216/rest-check/issues"

// BuildInfo identifies the running binary.
type BuildInfo struct {
	Version string // e.g. "1.0.0" or "dev"
	Commit  string // may be empty
}

func (b BuildInfo) String() string {
	s := "restcheck " + b.Version
	if b.Commit != "" {
		s += " (" + b.Commit + ")"
	}
	return fmt.Sprintf("%s %s %s/%s", s, runtime.Version(), runtime.GOOS, runtime.GOARCH)
}

// Version prints the version line for `restcheck version`.
func Version(w io.Writer, b BuildInfo) {
	fmt.Fprintln(w, b)
}

// Text prints preformatted text such as the help message.
func Text(w io.Writer, s string) {
	fmt.Fprint(w, s)
}

// UsageError prints a command-line error followed by the usage text.
func UsageError(w io.Writer, err error, usage string) {
	fmt.Fprintf(w, "error: %v\n\n%s", err, usage)
}

// InternalError prints a recovered panic with the information needed for a
// bug report.
func InternalError(w io.Writer, v any, stack []byte, b BuildInfo) {
	fmt.Fprintf(w, "internal error: %v\n\n%s\nThis is a bug in restcheck. Please report it at %s\nand include the output above and this version line:\n  %s\n",
		v, stack, IssuesURL, b)
}
