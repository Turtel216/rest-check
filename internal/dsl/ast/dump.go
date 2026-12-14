package ast

import (
	"fmt"
	"io"
	"strconv"
	"strings"

	"github.com/Turtel216/rest-check/internal/source"
)

// Dump writes a deterministic, indented description of f for golden tests
// and debugging. Every node is followed by its span as line:col-line:col.
// Literal text is Go-quoted and variable references are written as
// ${NAME} or ${NAME:-default}.
func Dump(w io.Writer, f *File) {
	d := dumper{w: w}
	d.line(0, "file %q", f.Name)
	for _, t := range f.Tests {
		d.test(t)
	}
}

type dumper struct{ w io.Writer }

func (d dumper) line(depth int, format string, args ...any) {
	fmt.Fprintf(d.w, "%s%s\n", strings.Repeat("  ", depth), fmt.Sprintf(format, args...))
}

func (d dumper) test(t *Test) {
	d.line(1, "test")
	r := &t.Request
	d.line(2, "request %s %s %s", span(r.Loc), r.Method, tmpl(&r.URL))
	for i := range t.Headers {
		h := &t.Headers[i]
		d.line(2, "header %s %q %s", span(h.Loc), h.Name, tmpl(&h.Value))
	}
	switch b := t.Body.(type) {
	case nil:
	case *InlineBody:
		d.line(2, "body inline %s %s", span(b.Loc), tmpl(&b.Text))
	case *FileBody:
		d.line(2, "body file %s @%s", span(b.Loc), tmpl(&b.Path))
	case *FormBody:
		d.line(2, "body form %s", span(b.Loc))
		for _, it := range b.Items {
			d.formItem(it)
		}
	default:
		d.line(2, "body %T", b)
	}
	for _, e := range t.Expects {
		d.line(2, "expect %s %s", span(e.Span()), expect(e))
	}
}

func (d dumper) formItem(it FormItem) {
	switch it := it.(type) {
	case *FormField:
		d.line(3, "field %s %q = %s", span(it.Loc), it.Key, tmpl(&it.Value))
	case *FormFile:
		d.line(3, "file %s %q = @%s", span(it.Loc), it.Key, tmpl(&it.Path))
		for i := range it.Attrs {
			a := &it.Attrs[i]
			d.line(4, "attr %s %s = %s", span(a.Loc), a.Name, tmpl(&a.Value))
		}
	default:
		d.line(3, "item %T", it)
	}
}

func expect(e Expect) string {
	switch e := e.(type) {
	case *StatusExpect:
		return fmt.Sprintf("Status %d", e.Code)
	case *LatencyExpect:
		op := "<"
		if e.Inclusive {
			op = "<="
		}
		return fmt.Sprintf("Latency %s %s", op, e.Max)
	case *BodyContainsExpect:
		return "BodyContains " + tmpl(&e.Needle)
	case *JSONPathExpect:
		return fmt.Sprintf("JsonPath %q == %s", e.Path, jsonValue(&e.Want))
	default:
		return fmt.Sprintf("%T", e)
	}
}

func jsonValue(v *JSONValue) string {
	switch v.Kind {
	case JSONString:
		return "string " + tmpl(&v.String)
	case JSONNumber:
		return "number " + v.Literal
	case JSONBool:
		return "bool " + v.Literal
	case JSONNull:
		return "null"
	case JSONVar:
		return "var " + varRef(v.Var)
	default:
		return fmt.Sprintf("kind(%d)", v.Kind)
	}
}

// tmpl formats a template as its parts separated by spaces, an empty
// template is "".
func tmpl(t *Template) string {
	if len(t.Parts) == 0 {
		return `""`
	}
	parts := make([]string, len(t.Parts))
	for i, p := range t.Parts {
		switch p := p.(type) {
		case *Literal:
			parts[i] = strconv.Quote(p.Text)
		case *VarRef:
			parts[i] = varRef(p)
		default:
			parts[i] = fmt.Sprintf("%T", p)
		}
	}
	return strings.Join(parts, " ")
}

func varRef(v *VarRef) string {
	if v == nil {
		return "${?}"
	}
	if v.HasDefault {
		return "${" + v.Name + ":-" + v.Default + "}"
	}
	return "${" + v.Name + "}"
}

func span(s source.Span) string {
	return fmt.Sprintf("%d:%d-%d:%d", s.Start.Line, s.Start.Col, s.End.Line, s.End.Col)
}
