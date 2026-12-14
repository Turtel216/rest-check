package lexer

import (
	"strconv"
	"strings"
	"testing"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/source"
)

func TestLinesClassify(t *testing.T) {
	src := "  # c\n" +
		"GET http://x\n" +
		"\t\n" +
		"Header:Accept: a\n" +
		"BODY @f\n" +
		"FORM a=b\n" +
		"FILE a=@b\n" +
		"  EXPECT Status 200\n" +
		"VAR x\n" +
		"get http://x\n" +
		"EXPECTED\n" +
		"{\r\n"
	want := []struct {
		kind   Kind
		word   string
		wordAt int
	}{
		{Comment, "#", 2},
		{Request, "GET", 0},
		{Blank, "", 1},
		{Header, "Header:", 0},
		{Body, "BODY", 0},
		{Form, "FORM", 0},
		{File, "FILE", 0},
		{Expect, "EXPECT", 2},
		{Reserved, "VAR", 0},
		{Other, "get", 0},
		{Other, "EXPECTED", 0},
		{Other, "{", 0},
	}
	lines := Lines(source.NewFile("a.rc", []byte(src)))
	if len(lines) != len(want) {
		t.Fatalf("got %d lines, want %d", len(lines), len(want))
	}
	for i, w := range want {
		l := lines[i]
		if l.Num != i+1 || l.Kind != w.kind || l.Word != w.word || l.WordAt != w.wordAt {
			t.Errorf("line %d: got {num %d kind %d word %q at %d}, want {kind %d word %q at %d}",
				i+1, l.Num, l.Kind, l.Word, l.WordAt, w.kind, w.word, w.wordAt)
		}
	}
	if last := lines[len(lines)-1]; last.Text != "{" {
		t.Errorf("CRLF not stripped: %q", last.Text)
	}
}

// cursorOn returns a cursor at the start of a one-line file holding text,
// and the diagnostics it reports.
func cursorOn(text string) (*Cursor, *[]diag.Diagnostic) {
	f := source.NewFile("a.rc", []byte(text))
	l := Lines(f)[0]
	var ds []diag.Diagnostic
	c := NewCursor(f, &l, func(d diag.Diagnostic) { ds = append(ds, d) })
	c.SetIndex(0)
	return c, &ds
}

func dump(t *ast.Template) string {
	if len(t.Parts) == 0 {
		return `""`
	}
	var out []string
	for _, p := range t.Parts {
		switch p := p.(type) {
		case *ast.Literal:
			out = append(out, strconv.Quote(p.Text))
		case *ast.VarRef:
			if p.HasDefault {
				out = append(out, "${"+p.Name+":-"+p.Default+"}")
			} else {
				out = append(out, "${"+p.Name+"}")
			}
		}
	}
	return strings.Join(out, " ")
}

func TestTemplate(t *testing.T) {
	tests := []struct {
		in, want string
		ok       bool
		codes    int
	}{
		{"plain text", `"plain text"`, true, 0},
		{"", `""`, true, 0},
		{"a${X}b", `"a" ${X} "b"`, true, 0},
		{"${A}${B:-d #e}", `${A} ${B:-d #e}`, true, 0},
		{"$${X} $NAME $", `"${X} $NAME $"`, true, 0},
		{"${X:-}", `${X:-}`, true, 0},
		{"${X", `""`, false, 1},
		{"a${1X}b", `"a" "b"`, false, 1},
		{"${}", `""`, false, 1},
		{"${X-d}", `""`, false, 1},
	}
	for _, tt := range tests {
		c, ds := cursorOn(tt.in)
		tmpl, ok := c.Template(len(tt.in))
		if got := dump(&tmpl); got != tt.want || ok != tt.ok || len(*ds) != tt.codes {
			t.Errorf("Template(%q) = %s, %v with %d diagnostics; want %s, %v with %d", tt.in, got, ok, len(*ds), tt.want, tt.ok, tt.codes)
		}
		for _, d := range *ds {
			if d.Code != diag.E0111 {
				t.Errorf("Template(%q) reported %s, want E0111", tt.in, d.Code)
			}
		}
		if c.Index() != len(tt.in) {
			t.Errorf("Template(%q) stopped at %d", tt.in, c.Index())
		}
	}
}

func TestTemplateSpans(t *testing.T) {
	c, _ := cursorOn("ab${X}c")
	tmpl, _ := c.Template(7)
	want := []string{"a.rc:1:1-a.rc:1:3", "a.rc:1:3-a.rc:1:7", "a.rc:1:7-a.rc:1:8"}
	for i, p := range tmpl.Parts {
		s := p.Span()
		if got := s.Start.String() + "-" + s.End.String(); got != want[i] {
			t.Errorf("part %d span = %s, want %s", i, got, want[i])
		}
	}
}

func TestString(t *testing.T) {
	tests := []struct {
		in          string
		interpolate bool
		want        string
		ok          bool
		rest        string
		diags       int
	}{
		{`"" x`, true, `""`, true, " x", 0},
		{`"a b" # c`, true, `"a b"`, true, " # c", 0},
		{`"q\"\\\/\b\f\n\r\t"`, true, `"q\"\\/\b\f\n\r\t"`, true, "", 0},
		{`"é€"`, true, `"é€"`, true, "", 0},
		{`"😀"`, true, `"😀"`, true, "", 0},
		{`"\ude00\ud83d"`, true, `"��"`, true, "", 0},
		{`"\ud83d x"`, true, `"� x"`, true, "", 0},
		{`"a${X}b"`, true, `"a" ${X} "b"`, true, "", 0},
		{`"a${X}b"`, false, `"a${X}b"`, true, "", 0},
		{`"$${X}"`, true, `"${X}"`, true, "", 0},
		{`"$${X}"`, false, `"$${X}"`, true, "", 0},
		{`"abc`, true, `"abc"`, false, "", 1},
		{`"a\qb"`, true, `"ab"`, false, "", 1},
		{`"\u12"`, true, `""`, false, "", 1},
		{`"a\`, true, `"a"`, false, "", 2},
		{`"${X" y`, true, `""`, false, " y", 1},
		{`x`, true, `""`, false, "x", 0},
	}
	for _, tt := range tests {
		c, ds := cursorOn(tt.in)
		tmpl, ok := c.String(tt.interpolate)
		if got := dump(&tmpl); got != tt.want || ok != tt.ok || c.Rest() != tt.rest {
			t.Errorf("String(%q, %v) = %s, %v, rest %q; want %s, %v, rest %q", tt.in, tt.interpolate, got, ok, c.Rest(), tt.want, tt.ok, tt.rest)
		}
		if len(*ds) != tt.diags {
			t.Errorf("String(%q): %d diagnostics, want %d", tt.in, len(*ds), tt.diags)
		}
	}
}

func TestStringSpanCoversQuotes(t *testing.T) {
	c, _ := cursorOn(`"ab" x`)
	tmpl, _ := c.String(true)
	if got := tmpl.Loc.Start.Col*10 + tmpl.Loc.End.Col; got != 15 {
		t.Errorf("span = %v-%v, want columns 1-5", tmpl.Loc.Start, tmpl.Loc.End)
	}
}

func TestContentEndAndAtEnd(t *testing.T) {
	tests := []struct {
		in     string
		end    int
		atEnd  bool
		atComm bool
	}{
		{"value", 5, false, false},
		{"value  ", 5, false, false},
		{"a#b", 3, false, false},
		{"a #b", 1, false, false},
		{"\t# c", 0, true, false},
		{"", 0, true, false},
	}
	for _, tt := range tests {
		c, _ := cursorOn(tt.in)
		if got := c.ContentEnd(); got != tt.end {
			t.Errorf("ContentEnd(%q) = %d, want %d", tt.in, got, tt.end)
		}
		if got := c.AtEnd(); got != tt.atEnd {
			t.Errorf("AtEnd(%q) = %v, want %v", tt.in, got, tt.atEnd)
		}
	}
}

func TestIsVarName(t *testing.T) {
	for _, s := range []string{"A", "_", "a_1", "API_TOKEN"} {
		if !IsVarName(s) {
			t.Errorf("IsVarName(%q) = false", s)
		}
	}
	for _, s := range []string{"", "1A", "A-B", "A B", "é"} {
		if IsVarName(s) {
			t.Errorf("IsVarName(%q) = true", s)
		}
	}
}
