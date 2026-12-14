package ast

import (
	"bytes"
	"testing"
	"time"

	"github.com/Turtel216/rest-check/internal/source"
)

func sp(line, from, to int) source.Span {
	return source.Span{
		Start: source.Pos{File: "a.rc", Line: line, Col: from},
		End:   source.Pos{File: "a.rc", Line: line, Col: to},
	}
}

func lit(s string) Template { return Template{Parts: []Part{&Literal{Text: s}}} }

func TestIsLiteral(t *testing.T) {
	if !(&Template{}).IsLiteral() || !(&Template{Parts: []Part{&Literal{Text: "x"}}}).IsLiteral() {
		t.Error("templates without references must be literal")
	}
	if (&Template{Parts: []Part{&Literal{Text: "x"}, &VarRef{Name: "A"}}}).IsLiteral() {
		t.Error("a template with a reference is not literal")
	}
}

func TestDump(t *testing.T) {
	f := &File{Name: "a.rc", Tests: []*Test{{
		Request: Request{Loc: sp(1, 1, 20), Method: "POST", URL: Template{Parts: []Part{
			&VarRef{Name: "BASE", Default: "http://x", HasDefault: true}, &Literal{Text: "/u"},
		}}},
		Headers: []Header{{Loc: sp(2, 1, 30), Name: "Authorization", Value: Template{Parts: []Part{
			&Literal{Text: "Bearer "}, &VarRef{Name: "TOKEN"},
		}}}},
		Body: &FormBody{Loc: sp(3, 1, 9), Items: []FormItem{
			&FormField{Loc: sp(3, 1, 9), Key: "k", Value: lit("v")},
			&FormFile{Loc: sp(4, 1, 30), Key: "f", Path: lit("a b.png"), Attrs: []PartAttr{
				{Loc: sp(4, 20, 30), Name: "type", Value: lit("image/png")},
			}},
		}},
		Expects: []Expect{
			&StatusExpect{Loc: sp(5, 1, 18), Code: 201},
			&LatencyExpect{Loc: sp(6, 1, 20), Max: 2 * time.Second, Inclusive: true},
			&BodyContainsExpect{Loc: sp(7, 1, 20), Needle: Template{}},
			&JSONPathExpect{Loc: sp(8, 1, 30), Path: "a.b", Want: JSONValue{Kind: JSONNumber, Literal: "1.5"}},
			&JSONPathExpect{Loc: sp(9, 1, 30), Path: "c", Want: JSONValue{Kind: JSONVar, Var: &VarRef{Name: "N"}}},
		},
	}}}
	var buf bytes.Buffer
	Dump(&buf, f)
	want := `file "a.rc"
  test
    request 1:1-1:20 POST ${BASE:-http://x} "/u"
    header 2:1-2:30 "Authorization" "Bearer " ${TOKEN}
    body form 3:1-3:9
      field 3:1-3:9 "k" = "v"
      file 4:1-4:30 "f" = @"a b.png"
        attr 4:20-4:30 type = "image/png"
    expect 5:1-5:18 Status 201
    expect 6:1-6:20 Latency <= 2s
    expect 7:1-7:20 BodyContains ""
    expect 8:1-8:30 JsonPath "a.b" == number 1.5
    expect 9:1-9:30 JsonPath "c" == var ${N}
`
	if got := buf.String(); got != want {
		t.Errorf("Dump =\n%s\nwant\n%s", got, want)
	}
}
