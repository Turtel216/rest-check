package diag

import (
	"testing"

	"github.com/Turtel216/rest-check/internal/source"
)

func at(file string, line int) source.Span {
	p := source.Pos{File: file, Line: line, Col: 1}
	return source.Span{Start: p, End: p}
}

func TestBlocking(t *testing.T) {
	ds := []Diagnostic{
		{Severity: Warning, Code: "W0203"},
		{Severity: Note, Code: "I0301"},
	}
	if HasErrors(ds, false) {
		t.Error("warnings and notes must not block without --strict")
	}
	if !HasErrors(ds, true) {
		t.Error("warnings must block under --strict")
	}
	if got := CountBlocking(ds, true); got != 1 {
		t.Errorf("CountBlocking(strict) = %d, want 1 (notes never block)", got)
	}

	ds = append(ds, Diagnostic{Severity: Error, Code: "E0101"})
	if got := CountBlocking(ds, false); got != 1 {
		t.Errorf("CountBlocking = %d, want 1", got)
	}
	if got := CountSeverity(ds, Warning); got != 1 {
		t.Errorf("CountSeverity(Warning) = %d, want 1", got)
	}
}

func TestSort(t *testing.T) {
	ds := []Diagnostic{
		{Code: "c", Span: at("b.rc", 1)},
		{Code: "b", Span: at("a.rc", 7)},
		{Code: "a", Span: at("a.rc", 2)},
		{Code: "a2", Span: at("a.rc", 2)},
		{Code: "usage"},
	}
	Sort(ds)
	var got []string
	for _, d := range ds {
		got = append(got, d.Code)
	}
	want := []string{"usage", "a", "a2", "b", "c"}
	for i := range want {
		if got[i] != want[i] {
			t.Fatalf("order = %v, want %v", got, want)
		}
	}
}

func TestCodesRegistry(t *testing.T) {
	seen := make(map[string]bool)
	for _, c := range Codes() {
		if seen[c.Code] {
			t.Errorf("code %s is registered twice", c.Code)
		}
		seen[c.Code] = true
		want := map[byte]Severity{'E': Error, 'W': Warning, 'I': Note}[c.Code[0]]
		if c.Severity != want {
			t.Errorf("code %s has severity %v, want %v from its prefix", c.Code, c.Severity, want)
		}
		if c.Summary == "" {
			t.Errorf("code %s has no summary", c.Code)
		}
	}
}
