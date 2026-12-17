package lexer

import (
	"fmt"
	"strconv"
	"strings"
	"unicode/utf16"
	"unicode/utf8"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/source"
)

// Cursor scans the tokens of one line. Its methods advance past what they
// recognize and report malformed input through the Report callback; they
// never panic on any input.
type Cursor struct {
	file   *source.File
	line   *Line
	i      int // index into line.Text
	report func(diag.Diagnostic)
}

// NewCursor returns a cursor at the start of the first token of l. report
// receives every diagnostic the cursor produces.
func NewCursor(f *source.File, l *Line, report func(diag.Diagnostic)) *Cursor {
	return &Cursor{file: f, line: l, i: l.WordAt, report: report}
}

func (c *Cursor) Index() int { return c.i }

// SetIndex moves the cursor to index i within the line.
func (c *Cursor) SetIndex(i int) { c.i = max(0, min(i, len(c.line.Text))) }

// Span returns the span of the line's bytes [from, to).
func (c *Cursor) Span(from, to int) source.Span {
	return c.file.Span(c.line.Offset+from, c.line.Offset+to)
}

// Rest returns the unread part of the line.
func (c *Cursor) Rest() string { return c.line.Text[c.i:] }

// Peek returns the next byte, or 0 at the end of the line.
func (c *Cursor) Peek() byte {
	if c.i < len(c.line.Text) {
		return c.line.Text[c.i]
	}
	return 0
}

// SkipSpace skips whitespace and returns how many bytes it skipped.
func (c *Cursor) SkipSpace() int {
	start := c.i
	for c.i < len(c.line.Text) && IsSpace(c.line.Text[c.i]) {
		c.i++
	}
	return c.i - start
}

// Accept advances past s if the unread text starts with it.
func (c *Cursor) Accept(s string) bool {
	if strings.HasPrefix(c.Rest(), s) {
		c.i += len(s)
		return true
	}
	return false
}

// Word reads a run of non-whitespace bytes and returns it with its start.
func (c *Cursor) Word() (word string, start int) { return c.Until("") }

// AtCommentStart reports whether the cursor is at a # that starts a
// trailing comment, one preceded by whitespace.
func (c *Cursor) AtCommentStart() bool {
	return c.i > 0 && c.i < len(c.line.Text) && c.line.Text[c.i] == '#' && IsSpace(c.line.Text[c.i-1])
}

// AtEnd skips whitespace and reports whether only a trailing comment, or
// nothing, is left on the line.
func (c *Cursor) AtEnd() bool {
	c.SkipSpace()
	return c.i == len(c.line.Text) || c.AtCommentStart()
}

// ContentEnd returns the index where a trailing comment starts on the line,
// or the line length, ignoring whitespace before it. It looks only at
// unquoted text from the cursor on.
func (c *Cursor) ContentEnd() int {
	t := c.line.Text
	end := len(t)
	for j := c.i; j < len(t); j++ {
		if t[j] == '#' && j > 0 && IsSpace(t[j-1]) {
			end = j
			break
		}
	}
	for end > c.i && IsSpace(t[end-1]) {
		end--
	}
	return end
}

// Template reads an unquoted template from the cursor up to index end,
// recognizing ${NAME}, ${NAME:-default} and the $${ escape.
// It reports false if a reference was malformed; the cursor is then at end.
func (c *Cursor) Template(end int) (ast.Template, bool) {
	b := newTemplateBuilder(c)
	ok := true
	for c.i < end {
		switch {
		case strings.HasPrefix(c.line.Text[c.i:end], "$${"):
			b.literal(c.i, c.i+3, "${")
			c.i += 3
		case strings.HasPrefix(c.line.Text[c.i:end], "${"):
			ref, refOK := c.varRef(end)
			if !refOK {
				b.flush()
				ok = false
				continue
			}
			b.ref(ref)
		default:
			b.literal(c.i, c.i+1, c.line.Text[c.i:c.i+1])
			c.i++
		}
	}
	return b.done(), ok
}

// varRef reads ${NAME} or ${NAME:-default} at the cursor, which must not
// run past end. On error it reports E0111 and skips past the closing brace,
// or to end if there is none.
func (c *Cursor) varRef(end int) (*ast.VarRef, bool) {
	start := c.i
	text := c.line.Text[:end]
	closing := strings.IndexByte(text[start:], '}')
	if closing < 0 {
		c.i = end
		c.report(diag.Diagnostic{
			Severity: diag.Error, Code: diag.E0111,
			Span:    c.Span(start, start+2),
			Message: "unterminated `${`",
			Label:   "no closing `}` on this line",
			Help:    "close the reference with `}`, or write `$${` for a literal `${`",
		})
		return nil, false
	}
	closing += start
	c.i = closing + 1
	inner := text[start+2 : closing]
	name, def, hasDefault := strings.Cut(inner, ":-")
	if !IsVarName(name) {
		c.report(diag.Diagnostic{
			Severity: diag.Error, Code: diag.E0111,
			Span:    c.Span(start, closing+1),
			Message: fmt.Sprintf("malformed variable reference `%s`", text[start:closing+1]),
			Label:   "expected `${NAME}` or `${NAME:-default}`",
			Help:    "names start with a letter or `_` and contain only letters, digits and `_`; write `$${` for a literal `${`",
		})
		return nil, false
	}
	return &ast.VarRef{Loc: c.Span(start, closing+1), Name: name, Default: def, HasDefault: hasDefault}, true
}

// IsVarName reports whether s is a valid variable name:
// [A-Za-z_][A-Za-z0-9_]*.
func IsVarName(s string) bool {
	if s == "" {
		return false
	}
	for i := 0; i < len(s); i++ {
		ch := s[i]
		letter := ch == '_' || ('a' <= ch && ch <= 'z') || ('A' <= ch && ch <= 'Z')
		if !letter && (i == 0 || ch < '0' || ch > '9') {
			return false
		}
	}
	return true
}

// String reads a double-quoted string literal with JSON escapes.
// With interpolate set, ${…} references and the $${ escape are
// recognized inside it; otherwise $ is literal. The template's span covers
// the quotes. It reports false, after reporting E0111, if the literal is
// unterminated or malformed; the cursor is then past the literal, or at the
// end of the line.
func (c *Cursor) String(interpolate bool) (ast.Template, bool) {
	start := c.i
	t := c.line.Text
	if c.Peek() != '"' {
		return ast.Template{Loc: c.Span(start, start)}, false
	}
	c.i++
	b := newTemplateBuilder(c)
	ok := true
	for {
		if c.i >= len(t) {
			c.report(diag.Diagnostic{
				Severity: diag.Error, Code: diag.E0111,
				Span:    c.Span(start, start+1),
				Message: "unterminated string literal",
				Label:   "this string is not closed on its line",
				Help:    "close it with `\"`; write `\\\"` for a quote inside a string",
			})
			tmpl := b.done()
			tmpl.Loc = c.Span(start, c.i)
			return tmpl, false
		}
		switch ch := t[c.i]; {
		case ch == '"':
			c.i++
			tmpl := b.done()
			tmpl.Loc = c.Span(start, c.i)
			return tmpl, ok
		case ch == '\\':
			if !c.escape(b) {
				ok = false
			}
		case interpolate && strings.HasPrefix(t[c.i:], "$${"):
			b.literal(c.i, c.i+3, "${")
			c.i += 3
		case interpolate && strings.HasPrefix(t[c.i:], "${"):
			// A reference ends at the first }, so it may not contain the
			// closing quote: stop the search there.
			refEnd := len(t)
			if q := strings.IndexByte(t[c.i:], '"'); q >= 0 {
				refEnd = c.i + q
			}
			ref, refOK := c.varRef(refEnd)
			if !refOK {
				b.flush()
				ok = false
				continue
			}
			b.ref(ref)
		default:
			b.literal(c.i, c.i+1, t[c.i:c.i+1])
			c.i++
		}
	}
}

// escape decodes the escape sequence at the cursor, which is at a
// backslash, and appends it to b.
func (c *Cursor) escape(b *templateBuilder) bool {
	t := c.line.Text
	start := c.i
	if start+1 >= len(t) {
		c.i = len(t)
		c.badEscape(start, c.i)
		return false
	}
	if s, ok := simpleEscape(t[start+1]); ok {
		c.i += 2
		b.literal(start, c.i, s)
		return true
	}
	if t[start+1] != 'u' {
		c.i += 2
		c.badEscape(start, c.i)
		return false
	}
	r, ok := c.hex4(start + 2)
	if !ok {
		// Skip the hex digits that are there, so a short escape does not
		// swallow the closing quote.
		c.i = start + 2
		for c.i < len(t) && c.i < start+6 && isHex(t[c.i]) {
			c.i++
		}
		c.badEscape(start, c.i)
		return false
	}
	c.i = start + 6
	if utf16.IsSurrogate(r) {
		// A high surrogate followed by \uDC00–\uDFFF is one character.
		// Lone surrogates decode to U+FFFD, as encoding/json does.
		if strings.HasPrefix(t[c.i:], `\u`) {
			if r2, ok := c.hex4(c.i + 2); ok {
				if dec := utf16.DecodeRune(r, r2); dec != utf8.RuneError {
					c.i += 6
					b.literal(start, c.i, string(dec))
					return true
				}
			}
		}
		r = utf8.RuneError
	}
	b.literal(start, c.i, string(r))
	return true
}

// simpleEscape decodes the single-character JSON escape \ch.
func simpleEscape(ch byte) (string, bool) {
	switch ch {
	case '"', '\\', '/':
		return string(ch), true
	case 'b':
		return "\b", true
	case 'f':
		return "\f", true
	case 'n':
		return "\n", true
	case 'r':
		return "\r", true
	case 't':
		return "\t", true
	default:
		return "", false
	}
}

func isHex(ch byte) bool {
	return ('0' <= ch && ch <= '9') || ('a' <= ch && ch <= 'f') || ('A' <= ch && ch <= 'F')
}

func (c *Cursor) hex4(at int) (rune, bool) {
	t := c.line.Text
	if at+4 > len(t) {
		return 0, false
	}
	n, err := strconv.ParseUint(t[at:at+4], 16, 32)
	if err != nil {
		return 0, false
	}
	return rune(n), true
}

func (c *Cursor) badEscape(from, to int) {
	c.report(diag.Diagnostic{
		Severity: diag.Error, Code: diag.E0111,
		Span:    c.Span(from, to),
		Message: fmt.Sprintf("invalid escape `%s` in string literal", c.line.Text[from:to]),
		Label:   "not a JSON escape",
		Help:    "use one of `\\\"` `\\\\` `\\/` `\\b` `\\f` `\\n` `\\r` `\\t` `\\uXXXX`",
	})
}

// templateBuilder collects template parts, merging adjacent literals.
type templateBuilder struct {
	c     *Cursor
	parts []ast.Part
	lit   strings.Builder
	from  int // line index where the pending literal starts, or -1
	to    int
	start int
}

func newTemplateBuilder(c *Cursor) *templateBuilder {
	return &templateBuilder{c: c, from: -1, start: c.i}
}

func (b *templateBuilder) literal(from, to int, text string) {
	if b.from < 0 {
		b.from = from
	}
	b.to = to
	b.lit.WriteString(text)
}

func (b *templateBuilder) ref(r *ast.VarRef) {
	b.flush()
	b.parts = append(b.parts, r)
}

func (b *templateBuilder) flush() {
	if b.from >= 0 {
		b.parts = append(b.parts, &ast.Literal{Loc: b.c.Span(b.from, b.to), Text: b.lit.String()})
		b.lit.Reset()
		b.from = -1
	}
}

func (b *templateBuilder) done() ast.Template {
	b.flush()
	return ast.Template{Loc: b.c.Span(b.start, b.c.i), Parts: b.parts}
}

// Until reads bytes up to whitespace, a byte in stop, or the end of the
// line, and returns them with their start.
func (c *Cursor) Until(stop string) (s string, start int) {
	start = c.i
	for c.i < len(c.line.Text) && !IsSpace(c.line.Text[c.i]) && strings.IndexByte(stop, c.line.Text[c.i]) < 0 {
		c.i++
	}
	return c.line.Text[start:c.i], start
}
