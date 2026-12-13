package frontend

import (
	"context"
	"fmt"
	"strconv"
	"strings"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/discover"
	"github.com/Turtel216/rest-check/internal/model"
)

// Options configures Phase 1.
type Options struct {
	Paths []string // files and directories to search, empty means "."
}

// Load runs Phase 1. It discovers the test files, parses and plans them, and
// returns the Jobs in ID order together with every diagnostic. It performs
// no network I/O.
func Load(_ context.Context, opts Options) ([]*model.Job, []diag.Diagnostic) {
	files, diags := discover.Files(opts.Paths)
	if len(files) == 0 {
		if len(diags) == 0 {
			diags = append(diags, noFiles(opts.Paths))
		}
		return nil, diags
	}
	diags = append(diags, diag.Diagnostic{
		Severity: diag.Error,
		Message:  fmt.Sprintf("found %d test %s, but parsing .rc files is not implemented yet", len(files), plural(len(files), "file")),
	})
	return nil, diags
}

func noFiles(paths []string) diag.Diagnostic {
	if len(paths) == 0 {
		paths = []string{"."}
	}
	quoted := make([]string, len(paths))
	for i, p := range paths {
		quoted[i] = strconv.Quote(p)
	}
	return diag.Diagnostic{
		Severity: diag.Error,
		Message:  "no test files found in " + strings.Join(quoted, ", "),
		Help:     "test files end in " + discover.Ext + "; hidden directories and node_modules are not searched",
	}
}

func plural(n int, word string) string {
	if n == 1 {
		return word
	}
	return word + "s"
}
