package source

import "testing"

func TestFileLines(t *testing.T) {
	tests := []struct {
		name  string
		data  string
		lines []string
	}{
		{"empty", "", []string{""}},
		{"no final newline", "a\nb", []string{"a", "b"}},
		{"final newline", "a\nb\n", []string{"a", "b"}},
		{"crlf", "a\r\nb\r\n", []string{"a", "b"}},
		{"blank lines", "\n\nx\n", []string{"", "", "x"}},
		{"bom", "\xEF\xBB\xBFGET x\n", []string{"GET x"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			f := NewFile("a.rc", []byte(tt.data))
			if got := f.LineCount(); got != len(tt.lines) {
				t.Fatalf("LineCount() = %d, want %d", got, len(tt.lines))
			}
			for i, want := range tt.lines {
				if got := f.Line(i + 1); got != want {
					t.Errorf("Line(%d) = %q, want %q", i+1, got, want)
				}
			}
			if got := f.Line(len(tt.lines) + 1); got != "" {
				t.Errorf("Line past the end = %q, want empty", got)
			}
		})
	}
}

func TestFilePos(t *testing.T) {
	f := NewFile("a.rc", []byte("\xEF\xBB\xBFab\ncd\r\n\nef"))
	tests := []struct {
		offset    int
		line, col int
	}{
		{0, 1, 1}, // the BOM is dropped, so offset 0 is 'a'
		{1, 1, 2},
		{2, 1, 3}, // the \n ending line 1
		{3, 2, 1},
		{5, 2, 3}, // the \r
		{7, 3, 1}, // the empty line
		{8, 4, 1},
		{10, 4, 3}, // end of file
		{99, 4, 3}, // clamped
		{-1, 1, 1}, // clamped
	}
	for _, tt := range tests {
		want := Pos{File: "a.rc", Line: tt.line, Col: tt.col}
		if got := f.Pos(tt.offset); got != want {
			t.Errorf("Pos(%d) = %v, want %v", tt.offset, got, want)
		}
	}
	if got, want := f.LineStart(4), 8; got != want {
		t.Errorf("LineStart(4) = %d, want %d", got, want)
	}
}

func TestSet(t *testing.T) {
	a := NewFile("a.rc", nil)
	s := NewSet(a, nil)
	if s.File("a.rc") != a {
		t.Error("File(a.rc) did not return the added file")
	}
	if s.File("b.rc") != nil {
		t.Error("File(b.rc) should be nil")
	}
	var nilSet *Set
	if nilSet.File("a.rc") != nil {
		t.Error("a nil Set should hold no files")
	}
}
