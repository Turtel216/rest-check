package parser

import (
	"fmt"
	"strings"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/dsl/lexer"
)

// request parses the request line: METHOD URL.
func (p *parser) request(l *lexer.Line) {
	if p.haveRequest {
		p.report(diag.Diagnostic{
			Severity: diag.Error, Code: diag.E0101, Span: p.wordSpan(l),
			Message: "only one request line is allowed per file",
			Label:   "second request line",
			Help:    "multiple tests per file are not supported yet: move this request into its own .rc file (the rest of this file was not checked)",
			Related: []diag.Related{{Span: p.test.Request.MethodLoc, Message: "the first request line is here"}},
		})
		p.stop = true
		return
	}
	p.haveRequest = true

	c := p.cursor(l)
	method, start := c.Word()
	req := ast.Request{Method: method, MethodLoc: c.Span(start, c.Index())}
	if c.AtEnd() {
		p.errorAt(diag.E0110, req.MethodLoc, "missing URL", fmt.Sprintf("expected a URL after `%s`", method),
			fmt.Sprintf("write the request line as `%s https://example.com/path`", method))
		req.Loc = req.MethodLoc
		p.test.Request = req
		return
	}
	_, urlStart := c.Word()
	urlEnd := c.Index()
	c.SetIndex(urlStart)
	req.URL, _ = c.Template(urlEnd)
	req.Loc = c.Span(start, urlEnd)
	if !c.AtEnd() {
		p.errorAt(diag.E0110, c.Span(c.Index(), c.ContentEnd()), "unexpected text after the URL",
			"URLs cannot contain spaces",
			"encode spaces in the URL as `%20`; to add a comment, start it with ` #`")
	}
	p.test.Request = req
}

// looksLikeRequest reports whether l, the first line of a file that is not
// a request line, still looks like one: a method in the wrong case, or an
// all-caps word followed by something URL-like.
func looksLikeRequest(l *lexer.Line) bool {
	if isMethodFold(l.Word) {
		return true
	}
	for _, r := range l.Word {
		if r < 'A' || r > 'Z' {
			return false
		}
	}
	if _, ok := suggest(l.Word, lexer.Methods()); ok {
		return true // a typo such as POTS
	}
	rest := strings.TrimLeft(l.Text[l.WordAt+len(l.Word):], " \t")
	return strings.Contains(rest, "://") || strings.HasPrefix(rest, "${") || strings.HasPrefix(rest, "/")
}

func isMethodFold(word string) bool {
	for _, m := range lexer.Methods() {
		if strings.EqualFold(word, m) {
			return true
		}
	}
	return false
}

// unknownMethod reports E0102 for a request line whose method is not one
// of the supported ones, then parses the rest of the line as a request so
// that the headers and expectations after it are still checked.
func (p *parser) unknownMethod(l *lexer.Line) {
	help := "supported methods are " + strings.Join(lexer.Methods(), ", ")
	if s, ok := suggest(l.Word, lexer.Methods()); ok {
		help = fmt.Sprintf("did you mean `%s`?", s)
		if strings.EqualFold(s, l.Word) {
			help += " Methods are case-sensitive"
		}
	}
	p.errorAt(diag.E0102, p.wordSpan(l), fmt.Sprintf("unknown HTTP method `%s`", l.Word), "unknown method", help)
	p.request(l)
}

// header parses Header: Name: Value.
func (p *parser) header(l *lexer.Line) {
	if !p.allowedBeforeBody(l, "`Header:`") {
		return
	}
	c := p.cursor(l)
	c.Accept(lexer.KwHeader)
	c.SkipSpace()
	name, nameStart := c.Until(":")
	nameLoc := c.Span(nameStart, c.Index())
	const help = "write headers as `Header: Name: value`, for example `Header: Accept: application/json`"
	switch {
	case name == "":
		p.errorAt(diag.E0104, nameLoc, "missing header name", "expected a header name", help)
		return
	case c.Peek() != ':':
		p.errorAt(diag.E0104, nameLoc, fmt.Sprintf("missing `:` after the header name `%s`", name),
			"expected `:` after this", help)
		return
	}
	if i := strings.IndexFunc(name, func(r rune) bool { return !isTokenChar(r) }); i >= 0 {
		p.errorAt(diag.E0104, c.Span(nameStart+i, nameStart+i+1),
			fmt.Sprintf("invalid character in header name `%s`", name), "not allowed in a header name",
			"header names may contain letters, digits and !#$%&'*+-.^_`|~")
		return
	}
	c.Accept(":")
	c.SkipSpace()
	end := c.ContentEnd()
	if i := strings.IndexByte(c.Rest()[:end-c.Index()], '\r'); i >= 0 {
		at := c.Index() + i
		p.errorAt(diag.E0104, c.Span(at, at+1), "header value contains a carriage return",
			"CR is not allowed in header values", "remove the stray carriage return from the line")
		return
	}
	value, _ := c.Template(end)
	p.test.Headers = append(p.test.Headers, ast.Header{
		Loc: c.Span(l.WordAt, end), Name: name, NameLoc: nameLoc, Value: value,
	})
}

// isTokenChar reports whether r may appear in an HTTP token such as a
// header name (RFC 9110, section 5.6.2).
func isTokenChar(r rune) bool {
	switch {
	case 'a' <= r && r <= 'z', 'A' <= r && r <= 'Z', '0' <= r && r <= '9':
		return true
	default:
		return strings.ContainsRune("!#$%&'*+-.^_`|~", r)
	}
}

// allowedBeforeBody reports whether a line that must precede the body and
// the expectations, such as a header, is in place, and reports E0107 if it
// is not.
func (p *parser) allowedBeforeBody(l *lexer.Line, what string) bool {
	switch p.sec {
	case secBody, secForm:
		p.misplaced(l, what+" must come before the body", "move this line above the body", p.bodyLoc, "the body starts here")
		return false
	case secExpect:
		p.misplaced(l, what+" must come before the expectations", "move this line above the first EXPECT line", p.expectLoc, "the first expectation is here")
		return false
	default:
		return true
	}
}

// unknownDirective reports E0107 for a line that does not start with a
// known keyword.
func (p *parser) unknownDirective(l *lexer.Line) {
	help := "lines start with `Header:`, `BODY`, `FORM`, `FILE` or `EXPECT`; comments start with `#`"
	switch s, ok := suggest(l.Word, append(lexer.Directives(), lexer.Methods()...)); {
	case ok:
		help = fmt.Sprintf("did you mean `%s`?", s)
		if strings.EqualFold(s, l.Word) {
			help += " Keywords are case-sensitive"
		}
	case strings.ContainsAny(l.Word[:1], `{["`):
		help = "to send a request body, put a `BODY` line before it"
	}
	p.errorAt(diag.E0107, p.wordSpan(l), fmt.Sprintf("unknown directive `%s`", l.Word), "not a directive", help)
}
