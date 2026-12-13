package render

import (
	"bytes"
	"errors"
	"strings"
	"testing"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/model"
	"github.com/Turtel216/rest-check/internal/source"
)

func TestDiagnostics(t *testing.T) {
	var out, errOut bytes.Buffer
	r := New(&out, &errOut)
	pos := source.Pos{File: "tests/users/get.rc", Line: 3, Col: 31}
	r.Diagnostics([]diag.Diagnostic{
		{
			Severity: diag.Error, Code: "E0103", Message: "undefined variable `API_TOKEN`",
			Span: source.Span{Start: pos, End: pos}, Help: "pass --var API_TOKEN=…",
		},
		{Severity: diag.Error, Message: "no test files found"},
	})
	if errOut.Len() != 0 {
		t.Fatal("output must be buffered until Finish")
	}
	s := r.Finish(model.Summary{InputErrors: 2})
	if s.InputErrors != 2 {
		t.Errorf("Finish changed the summary: %+v", s)
	}
	want := "error: no test files found\n" +
		"error[E0103]: undefined variable `API_TOKEN`\n" +
		" --> tests/users/get.rc:3:31\n" +
		"  = help: pass --var API_TOKEN=…\n"
	if got := errOut.String(); got != want {
		t.Errorf("stderr =\n%s\nwant\n%s", got, want)
	}
	if out.Len() != 0 {
		t.Errorf("diagnostics leaked to stdout: %q", out.String())
	}
}

func TestBuildInfo(t *testing.T) {
	var buf bytes.Buffer
	Version(&buf, BuildInfo{Version: "1.2.3", Commit: "abc1234"})
	if got := buf.String(); !strings.HasPrefix(got, "restcheck 1.2.3 (abc1234) go") {
		t.Errorf("version line = %q", got)
	}
}

func TestUsageAndInternalError(t *testing.T) {
	var buf bytes.Buffer
	UsageError(&buf, errors.New("unknown flag: --nope"), "usage: ...\n")
	if got := buf.String(); got != "error: unknown flag: --nope\n\nusage: ...\n" {
		t.Errorf("usage error = %q", got)
	}

	buf.Reset()
	InternalError(&buf, "boom", []byte("stack"), BuildInfo{Version: "dev"})
	for _, want := range []string{"internal error: boom", "stack", IssuesURL, "restcheck dev"} {
		if !strings.Contains(buf.String(), want) {
			t.Errorf("internal error output lacks %q:\n%s", want, buf.String())
		}
	}
}
