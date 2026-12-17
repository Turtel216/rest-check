package parser

import (
	"fmt"
	"strings"
	"unicode/utf8"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/dsl/lexer"
	"github.com/Turtel216/rest-check/internal/source"
)

// Parse parses one test file. It always returns a File, and the
// diagnostics report every problem found. After an error the parser
// resumes at the next line. The File holds one Test when the
// file has a request line, and none otherwise.
//
// Parse never panics. Templates in the tree are left
// unresolved.
func Parse(f *source.File) (*ast.File, []diag.Diagnostic) {
	p := &parser{file: f, lines: lexer.Lines(f), test: &ast.Test{}}
	p.checkUTF8()
	p.parse()
	out := &ast.File{Name: f.Name()}
	if p.haveRequest {
		out.Tests = []*ast.Test{p.test}
	}
	return out, p.diags
}

// section is the part of the file the parser has reached. Directives must
// appear in the order request, headers, body, expectations.
type section uint8

const (
	secStart  section = iota // before the request line
	secHeader                // after the request line: headers, a body or expectations may follow
	secBody                  // after BODY @file: only expectations may follow
	secForm                  // within FORM and FILE lines
	secExpect                // after the first EXPECT line
)

type parser struct {
	file  *source.File
	lines []lexer.Line
	next  int // index of the next line to read
	diags []diag.Diagnostic

	test        *ast.Test
	sec         section
	haveRequest bool
	stop        bool         // a second request line was found; the rest is ignored
	firstLine   *lexer.Line  // first non-trivia line, if it is not a request line
	bodyLoc     *source.Span // the directive that started the body
	expectLoc   *source.Span // the first EXPECT keyword
}

func (p *parser) parse() {
	for p.next < len(p.lines) && !p.stop {
		l := &p.lines[p.next]
		p.next++
		if l.Kind == lexer.Blank || l.Kind == lexer.Comment {
			continue
		}
		if p.sec == secStart {
			p.sec = secHeader
			switch {
			case l.Kind == lexer.Request:
			case l.Kind == lexer.Other && looksLikeRequest(l):
				p.unknownMethod(l)
				continue
			default:
				p.firstLine = l
				if l.Kind == lexer.Other {
					continue // reported as E0101 at the end; one error per line
				}
			}
		}
		switch l.Kind {
		case lexer.Request:
			p.request(l)
		case lexer.Header:
			p.header(l)
		case lexer.Body:
			p.body(l)
		case lexer.Form, lexer.File:
			p.formItem(l)
		case lexer.Expect:
			p.expect(l)
		case lexer.Reserved:
			p.errorAt(diag.E0107, p.wordSpan(l), fmt.Sprintf("`%s` is reserved for future use", l.Word),
				"reserved directive", "this version of rest-check does not support it yet")
		default:
			p.unknownDirective(l)
		}
	}
	p.checkRequestFirst()
}

// checkRequestFirst reports E0101 when the file has no request line, or
// when something other than trivia precedes it.
func (p *parser) checkRequestFirst() {
	if p.firstLine == nil && p.haveRequest {
		return
	}
	if !p.haveRequest {
		span := p.file.Span(0, 0)
		label := "expected `METHOD URL`"
		help := "start the file with a request line, for example `GET https://example.com/users`"
		if p.firstLine != nil {
			span = p.wordSpan(p.firstLine)
			label = "expected `METHOD URL` before this line"
			if strings.Contains(p.firstLine.Word, "://") || strings.HasPrefix(p.firstLine.Word, "${") {
				label = "this URL has no method"
				help = fmt.Sprintf("put the HTTP method in front of the URL: `GET %s`", p.firstLine.Word)
			}
		}
		p.diags = append(p.diags, diag.Diagnostic{
			Severity: diag.Error, Code: diag.E0101, Span: span,
			Message: "missing request line", Label: label, Help: help,
		})
		return
	}
	p.diags = append(p.diags, diag.Diagnostic{
		Severity: diag.Error, Code: diag.E0101, Span: p.wordSpan(p.firstLine),
		Message: "the request line must come first",
		Label:   "this line comes before the request line",
		Help:    "move the request line to the top; only comments and blank lines may precede it",
		Related: []diag.Related{{Span: p.test.Request.MethodLoc, Message: "the request line is here"}},
	})
}

// checkUTF8 reports E0001 at the first byte that is not valid UTF-8.
func (p *parser) checkUTF8() {
	data := p.file.Data()
	for i := 0; i < len(data); {
		r, size := utf8.DecodeRune(data[i:])
		if r == utf8.RuneError && size == 1 {
			p.errorAt(diag.E0001, p.file.Span(i, i+1), "file is not valid UTF-8", "invalid byte",
				"save the file as UTF-8")
			return
		}
		i += size
	}
}

// cursor returns a cursor at the first token of l.
func (p *parser) cursor(l *lexer.Line) *lexer.Cursor {
	return lexer.NewCursor(p.file, l, p.report)
}

func (p *parser) report(d diag.Diagnostic) { p.diags = append(p.diags, d) }

func (p *parser) errorAt(code string, span source.Span, msg, label, help string) {
	p.report(diag.Diagnostic{Severity: diag.Error, Code: code, Span: span, Message: msg, Label: label, Help: help})
}

// wordSpan returns the span of the first token of l.
func (p *parser) wordSpan(l *lexer.Line) source.Span {
	return p.file.Span(l.Offset+l.WordAt, l.Offset+l.WordAt+len(l.Word))
}

// lineSpan returns the span of l from its first token to the end of its
// content, excluding a trailing comment.
func (p *parser) lineSpan(l *lexer.Line) source.Span {
	c := p.cursor(l)
	return c.Span(l.WordAt, c.ContentEnd())
}
