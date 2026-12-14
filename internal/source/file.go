package source

import (
	"bytes"
	"sort"
)

// bom is the UTF-8 byte order mark. A leading BOM is ignored.
var bom = []byte{0xEF, 0xBB, 0xBF}

// File is one loaded test file. It holds the whole content, so diagnostics
// can quote the offending line, and an index of line starts, so byte offsets
// convert to positions.
//
// A File is immutable after NewFile returns and safe for concurrent use.
type File struct {
	name  string
	data  []byte
	lines []int // byte offset of the start of each line
}

// NewFile returns a File named name (the slash-separated display name used
// in positions) holding data.
func NewFile(name string, data []byte) *File {
	data = bytes.TrimPrefix(data, bom)
	lines := []int{0}
	for i, b := range data {
		if b == '\n' && i+1 < len(data) {
			lines = append(lines, i+1)
		}
	}
	return &File{name: name, data: data, lines: lines}
}

func (f *File) Name() string { return f.name }

// Data returns the content of the file, without a leading BOM.
func (f *File) Data() []byte { return f.data }

func (f *File) LineCount() int { return len(f.lines) }

// LineStart returns the byte offset of the first byte of line n (1-based).
func (f *File) LineStart(n int) int { return f.lines[n-1] }

// Line returns the text of line n (1-based) without its line terminator
// (\n or \r\n). It returns "" for lines outside the file.
func (f *File) Line(n int) string {
	if n < 1 || n > len(f.lines) {
		return ""
	}
	start := f.lines[n-1]
	end := len(f.data)
	if n < len(f.lines) {
		end = f.lines[n] - 1 // the \n
	} else if end > start && f.data[end-1] == '\n' {
		end--
	}
	if end > start && f.data[end-1] == '\r' {
		end--
	}
	return string(f.data[start:end])
}

// Pos converts a byte offset into a position. Offsets past the end of the
// file are clamped to the end.
func (f *File) Pos(offset int) Pos {
	offset = max(0, min(offset, len(f.data)))
	i := sort.Search(len(f.lines), func(i int) bool { return f.lines[i] > offset }) - 1
	return Pos{File: f.name, Line: i + 1, Col: offset - f.lines[i] + 1}
}

// Span returns the span covering the byte offsets [start, end).
func (f *File) Span(start, end int) Span {
	return Span{Start: f.Pos(start), End: f.Pos(end)}
}

// Set is the collection of files loaded for a run, looked up by display
// name.
type Set struct {
	files map[string]*File
}

// NewSet returns a Set holding files. A later file replaces an earlier one
// with the same name.
func NewSet(files ...*File) *Set {
	s := &Set{files: make(map[string]*File, len(files))}
	for _, f := range files {
		if f != nil {
			s.files[f.name] = f
		}
	}
	return s
}

// File returns the file with the given display name, or nil
func (s *Set) File(name string) *File {
	if s == nil {
		return nil
	}
	return s.files[name]
}
