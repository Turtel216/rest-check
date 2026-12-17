package parser

import (
	"testing"
	"time"

	"github.com/Turtel216/rest-check/internal/source"
)

func TestSuggest(t *testing.T) {
	methods := []string{"GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"}
	tests := []struct {
		word, want string
		ok         bool
	}{
		{"get", "GET", true},
		{"POTS", "POST", true},    // transposition
		{"DELTE", "DELETE", true}, // deletion
		{"OPTINOS", "OPTIONS", true},
		{"FETCH", "", false}, // two edits are too many for five letters
		{"XYZ", "", false},
	}
	for _, tt := range tests {
		got, ok := suggest(tt.word, methods)
		if ok != tt.ok || (ok && got != tt.want) {
			t.Errorf("suggest(%q) = %q, %v; want %q, %v", tt.word, got, ok, tt.want, tt.ok)
		}
	}
}

func TestEditDistance(t *testing.T) {
	tests := []struct {
		a, b string
		want int
	}{
		{"", "", 0},
		{"abc", "", 3},
		{"", "abc", 3},
		{"abc", "abc", 0},
		{"abc", "acb", 1},
		{"kitten", "sitting", 3},
		{"ca", "abc", 3}, // optimal string alignment, not full Damerau
	}
	for _, tt := range tests {
		if got := editDistance(tt.a, tt.b); got != tt.want {
			t.Errorf("editDistance(%q, %q) = %d, want %d", tt.a, tt.b, got, tt.want)
		}
	}
}

func TestIsJSONNumber(t *testing.T) {
	for _, s := range []string{"0", "-0", "1", "-12", "1.5", "0.5", "1e3", "1E+3", "-1.5e-3"} {
		if !isJSONNumber(s) {
			t.Errorf("isJSONNumber(%q) = false", s)
		}
	}
	for _, s := range []string{"", "-", "01", "1.", ".5", "+1", "1e", "1e+", "0x1", "1_000", "NaN", "--1"} {
		if isJSONNumber(s) {
			t.Errorf("isJSONNumber(%q) = true", s)
		}
	}
}

func TestParseDuration(t *testing.T) {
	tests := []struct {
		in   string
		want time.Duration
		ok   bool
	}{
		{"500", 500 * time.Millisecond, true},
		{"500ms", 500 * time.Millisecond, true},
		{"2s", 2 * time.Second, true},
		{"0", 0, true},
		{"ms", 0, false},
		{"s", 0, false},
		{"1.5s", 0, false},
		{"-1", 0, false},
		{"2m", 0, false},
		{"99999999999999999999", 0, false},
		{"9999999999999s", 0, false}, // overflows time.Duration
	}
	for _, tt := range tests {
		got, ok := parseDuration(tt.in)
		if got != tt.want || ok != tt.ok {
			t.Errorf("parseDuration(%q) = %v, %v; want %v, %v", tt.in, got, ok, tt.want, tt.ok)
		}
	}
}

func TestParseAlwaysReturnsAFile(t *testing.T) {
	file, ds := Parse(source.NewFile("x.rc", nil))
	if file == nil || file.Name != "x.rc" || len(file.Tests) != 0 {
		t.Errorf("Parse(empty) = %+v", file)
	}
	if len(ds) != 1 {
		t.Errorf("Parse(empty) gave %d diagnostics, want 1", len(ds))
	}
	file, ds = Parse(source.NewFile("x.rc", []byte("GET http://x\n")))
	if len(file.Tests) != 1 || len(ds) != 0 {
		t.Errorf("Parse(GET) = %d tests, %v", len(file.Tests), ds)
	}
}
