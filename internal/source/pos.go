package source

import "fmt"

// Pos is a position in a test file. Line and Col are 1-based, Col counts
// bytes within the line, plus one. A zero Line means the
// position refers to the file as a whole, and a zero File means it refers to
// no file at all (for example a command-line usage error).
type Pos struct {
	File      string
	Line, Col int
}

// IsValid reports whether p points at a line in a file.
func (p Pos) IsValid() bool { return p.File != "" && p.Line > 0 }

// String formats p as file:line:col, omitting the parts that are unknown.
func (p Pos) String() string {
	switch {
	case p.File == "":
		return ""
	case p.Line <= 0:
		return p.File
	case p.Col <= 0:
		return fmt.Sprintf("%s:%d", p.File, p.Line)
	default:
		return fmt.Sprintf("%s:%d:%d", p.File, p.Line, p.Col)
	}
}

// Compare orders positions by file, then line, then column. It returns -1, 0
// or +1, so it can be used with slices.SortFunc.
func (p Pos) Compare(q Pos) int {
	switch {
	case p.File != q.File:
		return cmpOrdered(p.File, q.File)
	case p.Line != q.Line:
		return cmpOrdered(p.Line, q.Line)
	default:
		return cmpOrdered(p.Col, q.Col)
	}
}

// Span is a half-open range [Start, End) within one file.
type Span struct{ Start, End Pos }

func cmpOrdered[T int | string](a, b T) int {
	switch {
	case a < b:
		return -1
	case a > b:
		return 1
	default:
		return 0
	}
}
