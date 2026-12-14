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

func TestDiagnosticsWithoutSource(t *testing.T) {
	var out, errOut bytes.Buffer
	r := New(&out, &errOut)
	pos := source.Pos{File: "tests/users/get.rc", Line: 3, Col: 31}
	r.Diagnostics([]diag.Diagnostic{
		{
			Severity: diag.Error, Code: "E0103", Message: "undefined variable `API_TOKEN`",
			Span: source.Span{Start: pos, End: pos}, Help: "pass --var API_TOKEN=…",
		},
		{Severity: diag.Error, Message: "no test files found"},
	}, nil)
	if errOut.Len() != 0 {
		t.Fatal("output must be buffered until Finish")
	}
	s := r.Finish(model.Summary{InputErrors: 2})
	if s.InputErrors != 2 {
		t.Errorf("Finish changed the summary: %+v", s)
	}
	want := "error: no test files found\n\n" +
		"error[E0103]: undefined variable `API_TOKEN`\n" +
		" --> tests/users/get.rc:3:31\n" +
		"  = help: pass --var API_TOKEN=…\n\n"
	if got := errOut.String(); got != want {
		t.Errorf("stderr =\n%s\nwant\n%s", got, want)
	}
	if out.Len() != 0 {
		t.Errorf("diagnostics leaked to stdout: %q", out.String())
	}
}

func TestWriteDiagnosticSnippets(t *testing.T) {
	src := "GET ${BASE_URL}/x\n" +
		"Header: Authorization: Bearer ${API_TOKEN}\n" +
		"\tBODY @a\n" +
		"x\n" +
		"x\n" +
		"x\n" +
		"x\n" +
		"x\n" +
		"x\n" +
		"FORM k=v\n"
	f := source.NewFile("a.rc", []byte(src))
	set := source.NewSet(f)
	span := func(line, from, to int) source.Span {
		start := f.LineStart(line)
		return f.Span(start+from, start+to)
	}
	tests := []struct {
		name string
		d    diag.Diagnostic
		want string
	}{
		{
			name: "caret under the span, with label and help",
			d: diag.Diagnostic{
				Severity: diag.Error, Code: "E0103", Message: "undefined variable `API_TOKEN`",
				Span: span(2, 30, 42), Label: "not set", Help: "pass --var API_TOKEN=…",
			},
			want: `error[E0103]: undefined variable ` + "`API_TOKEN`" + `
 --> a.rc:2:31
  |
2 | Header: Authorization: Bearer ${API_TOKEN}
  |                               ^^^^^^^^^^^^ not set
  |
  = help: pass --var API_TOKEN=…

`,
		},
		{
			name: "tabs are expanded and an empty span gets one caret",
			d: diag.Diagnostic{
				Severity: diag.Warning, Code: "W0000", Message: "m",
				Span: span(3, 1, 1),
			},
			want: `warning[W0000]: m
 --> a.rc:3:2
  |
3 |     BODY @a
  |     ^

`,
		},
		{
			name: "a span running past its line is marked to the end of the line",
			d: diag.Diagnostic{
				Severity: diag.Error, Code: "E0000", Message: "m",
				Span: source.Span{Start: f.Pos(f.LineStart(1) + 4), End: f.Pos(f.LineStart(2) + 3)},
			},
			want: `error[E0000]: m
 --> a.rc:1:5
  |
1 | GET ${BASE_URL}/x
  |     ^^^^^^^^^^^^^

`,
		},
		{
			name: "related spans in the same file, with a gap",
			d: diag.Diagnostic{
				Severity: diag.Error, Code: "E0105", Message: "multiple body definitions",
				Span: span(10, 0, 8), Label: "second body",
				Related: []diag.Related{
					{Span: span(3, 1, 8), Message: "first body"},
					{Span: span(1, 0, 3), Message: "elsewhere"},
					{Span: source.Span{Start: source.Pos{File: "b.rc", Line: 1, Col: 1}}, Message: "other file"},
				},
			},
			want: `error[E0105]: multiple body definitions
  --> a.rc:10:1
   |
 1 | GET ${BASE_URL}/x
   | --- elsewhere
...
 3 |     BODY @a
   |     ------- first body
...
10 | FORM k=v
   | ^^^^^^^^ second body
   = note: other file (b.rc:1:1)

`,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var buf bytes.Buffer
			WriteDiagnostic(&buf, &tt.d, set)
			if got := buf.String(); got != tt.want {
				t.Errorf("got\n%s\nwant\n%s", got, tt.want)
			}
		})
	}
}

func TestDisplayTextReplacesControlCharacters(t *testing.T) {
	if got, want := displayText("a\rb\x00c\xffd"), "a\uFFFDb\uFFFDc\uFFFDd"; got != want {
		t.Errorf("displayText = %q, want %q", got, want)
	}
}

func TestClosingLines(t *testing.T) {
	at := func(file string) source.Span {
		p := source.Pos{File: file, Line: 1, Col: 1}
		return source.Span{Start: p, End: p}
	}
	ds := []diag.Diagnostic{
		{Severity: diag.Error, Code: "E0101", Span: at("a.rc")},
		{Severity: diag.Warning, Code: "W0203", Span: at("b.rc")},
		{Severity: diag.Warning, Code: "W0203", Span: at("b.rc")},
	}

	var out, errOut bytes.Buffer
	r := New(&out, &errOut)
	r.Diagnostics(ds, nil)
	r.Aborted(true)
	r.Finish(model.Summary{})
	want := "error: aborting, 1 error and 2 warnings in 2 files (warnings are errors under --strict) — no requests were sent\n"
	if got := errOut.String(); !strings.HasSuffix(got, want) {
		t.Errorf("stderr ends with\n%q\nwant\n%q", got, want)
	}

	out.Reset()
	r = New(&out, &errOut)
	r.Diagnostics(ds[1:2], nil)
	r.Checked(4)
	r.Finish(model.Summary{})
	if got, want := out.String(), "checked 4 files · 0 errors · 1 warning\n"; got != want {
		t.Errorf("stdout = %q, want %q", got, want)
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
