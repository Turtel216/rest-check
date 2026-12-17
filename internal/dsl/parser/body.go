package parser

import (
	"fmt"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/dsl/lexer"
	"github.com/Turtel216/rest-check/internal/source"
)

// body parses a BODY line, an inline body or BODY @path.
func (p *parser) body(l *lexer.Line) {
	c := p.cursor(l)
	c.Word()
	spaced := c.SkipSpace() > 0
	allowed := p.bodyAllowed(l, "`BODY`")

	if c.Index() == len(l.Text) {
		b := p.inlineBody(l)
		if allowed {
			p.setBody(b, l, secBody)
		}
		return
	}
	if !spaced || c.Peek() != '@' {
		if allowed {
			p.errorAt(diag.E0112, c.Span(c.Index(), len(l.Text)), "malformed `BODY` line", "unexpected text after `BODY`",
				"write `BODY` alone on its line, folloewd by the body, or `BODY @path` to send a file")
		}
		p.inlineBody(l)
		return
	}
	c.Accept("@")
	path, ok := p.path(c, "BODY @path")
	if !ok {
		return
	}
	end := c.Index()
	if !c.AtEnd() {
		p.errorAt(diag.E0112, c.Span(c.Index(), c.ContentEnd()), "unexpected text after the body path",
			"not part of the path", "quote paths that contain spaces: `BODY @\"my file.json\"`")
		return
	}
	if allowed {
		p.setBody(&ast.FileBody{Loc: c.Span(l.WordAt, end), Path: path}, l, secBody)
	}
}

// inlineBody reads the lines after a BODY line up to the next line whose
// first token is EXPECT, or the end of the file. Leading
// and trailing blank lines are dropped and the rest are joined with \n,
// with indentation kept and no comment processing.
func (p *parser) inlineBody(l *lexer.Line) *ast.InlineBody {
	first := p.next
	for p.next < len(p.lines) && p.lines[p.next].Kind != lexer.Expect {
		p.next++
	}
	lines := p.lines[first:p.next]
	for len(lines) > 0 && lines[0].IsBlank() {
		lines = lines[1:]
	}
	for len(lines) > 0 && lines[len(lines)-1].IsBlank() {
		lines = lines[:len(lines)-1]
	}

	bodyLineEnd := l.Offset + len(l.Text)
	text := ast.Template{Loc: p.file.Span(bodyLineEnd, bodyLineEnd)}
	if len(lines) > 0 {
		last := &lines[len(lines)-1]
		text.Loc = p.file.Span(lines[0].Offset, last.Offset+len(last.Text))
	}
	prevEnd := -1
	for i := range lines {
		bl := &lines[i]
		if prevEnd >= 0 {
			text.Parts = append(text.Parts, &ast.Literal{Loc: p.file.Span(prevEnd, bl.Offset), Text: "\n"})
		}
		c := p.cursor(bl)
		c.SetIndex(0)
		t, _ := c.Template(len(bl.Text))
		text.Parts = append(text.Parts, t.Parts...)
		prevEnd = bl.Offset + len(bl.Text)
	}
	text.Parts = mergeLiterals(text.Parts)
	return &ast.InlineBody{
		Loc:  source.Span{Start: p.file.Pos(l.Offset + l.WordAt), End: p.file.Pos(max(bodyLineEnd, prevEnd))},
		Text: text,
	}
}

// mergeLiterals joins adjacent literals into one spanning both.
func mergeLiterals(parts []ast.Part) []ast.Part {
	out := parts[:0]
	for _, part := range parts {
		lit, ok := part.(*ast.Literal)
		if ok && len(out) > 0 {
			if prev, ok := out[len(out)-1].(*ast.Literal); ok {
				out[len(out)-1] = &ast.Literal{
					Loc:  source.Span{Start: prev.Loc.Start, End: lit.Loc.End},
					Text: prev.Text + lit.Text,
				}
				continue
			}
		}
		out = append(out, part)
	}
	return out
}

// formItem parses a FORM or FILE line. A run of them forms one body.
func (p *parser) formItem(l *lexer.Line) {
	fb, ok := p.test.Body.(*ast.FormBody)
	if !ok || p.sec != secForm {
		if !p.bodyAllowed(l, "`"+l.Word+"`") {
			return
		}
		fb = &ast.FormBody{}
		p.setBody(fb, l, secForm)
	}
	var item ast.FormItem
	if l.Kind == lexer.Form {
		item, ok = p.formField(l)
	} else {
		item, ok = p.formFile(l)
	}
	if !ok {
		return
	}
	if len(fb.Items) == 0 {
		fb.Loc = item.Span()
	}
	fb.Items = append(fb.Items, item)
	fb.Loc.End = item.Span().End
}

// formField parses FORM key=value.
func (p *parser) formField(l *lexer.Line) (*ast.FormField, bool) {
	c := p.cursor(l)
	c.Word()
	key, keyLoc, ok := p.formKey(c, "FORM key=value")
	if !ok {
		return nil, false
	}
	value, ok := p.value(c, c.ContentEnd())
	if !ok {
		return nil, false
	}
	end := c.Index()
	if !c.AtEnd() {
		p.errorAt(diag.E0112, c.Span(c.Index(), c.ContentEnd()), "unexpected text after the form value",
			"not part of the value", "quote values that contain spaces followed by `#`: `FORM key=\"a # b\"`")
		return nil, false
	}
	return &ast.FormField{Loc: c.Span(l.WordAt, end), Key: key, KeyLoc: keyLoc, Value: value}, true
}

// formFile parses FILE key=@path [type=...] [filename=...].
func (p *parser) formFile(l *lexer.Line) (*ast.FormFile, bool) {
	const syntax = "FILE key=@path"
	c := p.cursor(l)
	c.Word()
	key, keyLoc, ok := p.formKey(c, syntax)
	if !ok {
		return nil, false
	}
	if !c.Accept("@") {
		p.errorAt(diag.E0112, c.Span(c.Index(), c.Index()+1), "expected `@` before the file path",
			"expected `@`", "write `"+syntax+"`")
		return nil, false
	}
	path, ok := p.path(c, syntax)
	if !ok {
		return nil, false
	}
	item := &ast.FormFile{Key: key, KeyLoc: keyLoc, Path: path}
	end := c.Index()
	for !c.AtEnd() {
		attr, ok := p.partAttr(c, item.Attrs)
		if !ok {
			return nil, false
		}
		item.Attrs = append(item.Attrs, attr)
		end = c.Index()
	}
	item.Loc = c.Span(l.WordAt, end)
	return item, true
}

// partAttr parses one type=... or filename attribute of a FILE line.
func (p *parser) partAttr(c *lexer.Cursor, seen []ast.PartAttr) (ast.PartAttr, bool) {
	const help = "`FILE` accepts the attributes `type=…` and `filename=…`"
	name, start := c.Until("=")
	nameLoc := c.Span(start, c.Index())
	switch {
	case c.Peek() != '=':
		p.errorAt(diag.E0112, nameLoc, fmt.Sprintf("malformed attribute `%s`", name), "expected `name=value`", help)
		return ast.PartAttr{}, false
	case name != "type" && name != "filename":
		p.errorAt(diag.E0112, nameLoc, fmt.Sprintf("unknown attribute `%s`", name), "unknown attribute", help)
		return ast.PartAttr{}, false
	}
	for _, a := range seen {
		if a.Name == name {
			p.report(diag.Diagnostic{
				Severity: diag.Error, Code: diag.E0112, Span: nameLoc,
				Message: fmt.Sprintf("duplicate attribute `%s`", name), Label: "set again here",
				Related: []diag.Related{{Span: a.Loc, Message: "first set here"}},
			})
			return ast.PartAttr{}, false
		}
	}
	c.Accept("=")
	value, ok := p.value(c, -1)
	if !ok {
		return ast.PartAttr{}, false
	}
	return ast.PartAttr{Loc: c.Span(start, c.Index()), Name: name, Value: value}, true
}

// formKey reads the key=... prefix of a FORM or FILE line and leaves the
// cursor after the =.
func (p *parser) formKey(c *lexer.Cursor, syntax string) (string, source.Span, bool) {
	c.SkipSpace()
	key, start := c.Until("=")
	keyLoc := c.Span(start, c.Index())
	switch {
	case key == "":
		p.errorAt(diag.E0112, keyLoc, "missing form key", "expected a key", "write `"+syntax+"`")
		return "", keyLoc, false
	case c.Peek() != '=':
		p.errorAt(diag.E0112, keyLoc, fmt.Sprintf("expected `=` after the form key `%s`", key),
			"expected `=` after this", "write `"+syntax+"`")
		return "", keyLoc, false
	}
	c.Accept("=")
	return key, keyLoc, true
}

// value reads a ValueTemplate: a string literal, or an unquoted template
// up to end, or up to the next whitespace when end is negative.
func (p *parser) value(c *lexer.Cursor, end int) (ast.Template, bool) {
	if c.Peek() == '"' {
		return c.String(true)
	}
	if end < 0 {
		_, start := c.Word()
		end = c.Index()
		c.SetIndex(start)
	}
	return c.Template(end)
}

// path reads a PathTemplate after an @: a string literal, or an unquoted
// template up to the next whitespace.
func (p *parser) path(c *lexer.Cursor, syntax string) (ast.Template, bool) {
	if c.Peek() == 0 || lexer.IsSpace(c.Peek()) {
		p.errorAt(diag.E0112, c.Span(c.Index()-1, c.Index()), "missing path after `@`", "expected a path",
			"write `"+syntax+"`; quote paths that contain spaces")
		return ast.Template{}, false
	}
	return p.value(c, -1)
}

// bodyAllowed reports whether a body directive may appear here, and
// reports E0105 or E0107 if it may not.
func (p *parser) bodyAllowed(l *lexer.Line, what string) bool {
	_, isForm := p.test.Body.(*ast.FormBody)
	continuesForm := isForm && (l.Kind == lexer.Form || l.Kind == lexer.File)
	switch {
	case p.test.Body != nil && !continuesForm:
		p.report(diag.Diagnostic{
			Severity: diag.Error, Code: diag.E0105, Span: p.wordSpan(l),
			Message: "multiple body definitions",
			Label:   "a second body starts here",
			Help:    "a test sends at most one body: an inline `BODY`, `BODY @path`, or `FORM` and `FILE` lines",
			Related: []diag.Related{{Span: *p.bodyLoc, Message: "the first body starts here"}},
		})
		return false
	case p.sec == secExpect:
		p.misplaced(l, what+" must come before the expectations", "move the body above the first EXPECT line",
			p.expectLoc, "the first expectation is here")
		return false
	default:
		return true
	}
}

// setBody records b as the test's body, defined on line l, and moves the
// parser to section sec.
func (p *parser) setBody(b ast.Body, l *lexer.Line, sec section) {
	p.test.Body = b
	span := p.wordSpan(l)
	p.bodyLoc = &span
	p.sec = sec
}

// misplaced reports E0107 for a directive that is out of order, pointing
// at the line it should precede.
func (p *parser) misplaced(l *lexer.Line, msg, help string, anchor *source.Span, anchorMsg string) {
	d := diag.Diagnostic{
		Severity: diag.Error, Code: diag.E0107, Span: p.wordSpan(l),
		Message: msg, Label: "misplaced", Help: help,
	}
	if anchor != nil {
		d.Related = []diag.Related{{Span: *anchor, Message: anchorMsg}}
	}
	p.report(d)
}
