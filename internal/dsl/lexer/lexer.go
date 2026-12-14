package lexer

import (
	"slices"
	"strings"

	"github.com/Turtel216/rest-check/internal/source"
)

// Kind classifies a line by its first token.
type Kind uint8

// Line kinds.
const (
	Blank    Kind = iota // only whitespace
	Comment              // first non-whitespace character is #
	Request              // first token is an HTTP method
	Header               // starts with Header:
	Body                 // first token is BODY
	Form                 // first token is FORM
	File                 // first token is FILE
	Expect               // first token is EXPECT
	Reserved             // first token is reserved for a future directive
	Other                // anything else: body text, or a mistake
)

// Keywords that start a line. Keywords are case-sensitive.
const (
	KwHeader = "Header:"
	KwBody   = "BODY"
	KwForm   = "FORM"
	KwFile   = "FILE"
	KwExpect = "EXPECT"
)

func Methods() []string {
	return []string{"GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"}
}

func ReservedWords() []string {
	return []string{"VAR", "CAPTURE", "NAME", "TAGS", "TIMEOUT", "RETRY"}
}

// Directives returns the keywords that start a line after the request line.
func Directives() []string { return []string{KwHeader, KwBody, KwForm, KwFile, KwExpect} }

// Line is one line of a test file.
type Line struct {
	Num    int    // 1-based line number
	Offset int    // byte offset in the file of the first byte of Text
	Text   string // the line without its terminator (\n or \r\n)
	Kind   Kind
	// Word is the first token, the run of non-whitespace characters after
	// the indentation, or "Header:" for a Header line. It is empty for
	// blank lines. WordAt is its index in Text.
	Word   string
	WordAt int
}

// Lines splits f into lines and classifies each one.
func Lines(f *source.File) []Line {
	lines := make([]Line, f.LineCount())
	for i := range lines {
		n := i + 1
		lines[i] = classify(n, f.LineStart(n), f.Line(n))
	}
	return lines
}

func classify(num, offset int, text string) Line {
	l := Line{Num: num, Offset: offset, Text: text}
	at := 0
	for at < len(text) && IsSpace(text[at]) {
		at++
	}
	l.WordAt = at
	rest := text[at:]
	switch {
	case rest == "":
		l.Kind = Blank
		return l
	case rest[0] == '#':
		l.Kind = Comment
		l.Word = "#"
		return l
	case strings.HasPrefix(rest, KwHeader):
		l.Kind = Header
		l.Word = KwHeader
		return l
	}
	end := strings.IndexAny(rest, " \t")
	if end < 0 {
		end = len(rest)
	}
	l.Word = rest[:end]
	switch {
	case slices.Contains(Methods(), l.Word):
		l.Kind = Request
	case l.Word == KwBody:
		l.Kind = Body
	case l.Word == KwForm:
		l.Kind = Form
	case l.Word == KwFile:
		l.Kind = File
	case l.Word == KwExpect:
		l.Kind = Expect
	case slices.Contains(ReservedWords(), l.Word):
		l.Kind = Reserved
	default:
		l.Kind = Other
	}
	return l
}

// IsBlank reports whether the line holds only whitespace.
func (l *Line) IsBlank() bool { return l.Kind == Blank }

// IsSpace reports whether c is whitespace within a line: a space or a tab.
func IsSpace(c byte) bool { return c == ' ' || c == '\t' }
