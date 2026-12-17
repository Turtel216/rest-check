package parser

import (
	"fmt"
	"math"
	"strconv"
	"strings"
	"time"

	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/dsl/ast"
	"github.com/Turtel216/rest-check/internal/dsl/lexer"
	"github.com/Turtel216/rest-check/internal/source"
)

// Expectation kinds, as written after EXPECT.
const (
	kindStatus       = "Status"
	kindLatency      = "Latency"
	kindBodyContains = "BodyContains"
	kindJSONPath     = "JsonPath"
)

func expectKinds() []string {
	return []string{kindStatus, kindLatency, kindBodyContains, kindJSONPath}
}

// expect parses an EXPECT line.
func (p *parser) expect(l *lexer.Line) {
	if p.sec != secExpect {
		span := p.wordSpan(l)
		p.expectLoc = &span
		p.sec = secExpect
	}
	c := p.cursor(l)
	c.Word()
	if c.AtEnd() {
		p.errorAt(diag.E0108, p.wordSpan(l), "missing expectation after `EXPECT`", "expected an expectation",
			"for example `EXPECT Status 200`; the kinds are Status, Latency, BodyContains and JsonPath")
		return
	}
	kind, kindStart := c.Word()
	kindLoc := c.Span(kindStart, c.Index())
	var (
		e  ast.Expect
		ok bool
	)
	switch kind {
	case kindStatus:
		e, ok = p.expectStatus(c)
	case kindLatency:
		e, ok = p.expectLatency(c)
	case kindBodyContains:
		e, ok = p.expectBodyContains(c)
	case kindJSONPath:
		e, ok = p.expectJSONPath(c)
	default:
		help := "the kinds are Status, Latency, BodyContains and JsonPath"
		if s, found := suggest(kind, expectKinds()); found {
			help = fmt.Sprintf("did you mean `%s`?", s)
			if strings.EqualFold(s, kind) {
				help += " Keywords are case-sensitive"
			}
		}
		p.errorAt(diag.E0108, kindLoc, fmt.Sprintf("unknown expectation `%s`", kind), "unknown kind", help)
		return
	}
	if !ok {
		return
	}
	end := c.Index()
	if !c.AtEnd() {
		p.errorAt(diag.E0108, c.Span(c.Index(), c.ContentEnd()), "unexpected text after the expectation",
			"not part of the expectation", "start a comment with ` #`")
		return
	}
	setLoc(e, c.Span(l.WordAt, end))
	p.test.Expects = append(p.test.Expects, e)
}

func setLoc(e ast.Expect, loc source.Span) {
	switch e := e.(type) {
	case *ast.StatusExpect:
		e.Loc = loc
	case *ast.LatencyExpect:
		e.Loc = loc
	case *ast.BodyContainsExpect:
		e.Loc = loc
	case *ast.JSONPathExpect:
		e.Loc = loc
	}
}

// operand skips the whitespace after a keyword and reports E0108 if the
// line ends there.
func (p *parser) operand(c *lexer.Cursor, after, example string) bool {
	if c.SkipSpace() == 0 || c.AtEnd() {
		at := c.Index()
		p.errorAt(diag.E0108, c.Span(at, at), fmt.Sprintf("expected %s", after), "expected more here",
			"write `"+example+"`")
		return false
	}
	return true
}

// expectStatus parses Status <int>.
func (p *parser) expectStatus(c *lexer.Cursor) (ast.Expect, bool) {
	const example = "EXPECT Status 200"
	if !p.operand(c, "a status code after `Status`", example) {
		return nil, false
	}
	word, start := c.Word()
	loc := c.Span(start, c.Index())
	code, err := strconv.Atoi(word)
	switch {
	case err != nil || !isDigits(word):
		p.errorAt(diag.E0108, loc, fmt.Sprintf("invalid status code `%s`", word), "not an integer",
			"write `"+example+"`; status classes such as `2xx` are not supported yet")
		return nil, false
	case code < 100 || code > 599:
		p.errorAt(diag.E0108, loc, fmt.Sprintf("status code %s is out of range", word), "not between 100 and 599",
			"HTTP status codes are integers from 100 to 599")
		return nil, false
	}
	return &ast.StatusExpect{Code: code}, true
}

// expectLatency parses Latency (< | <=) <duration>.
func (p *parser) expectLatency(c *lexer.Cursor) (ast.Expect, bool) {
	const example = "EXPECT Latency < 500ms"
	if !p.operand(c, "`<` or `<=` after `Latency`", example) {
		return nil, false
	}
	op, opStart := c.Word()
	if op != "<" && op != "<=" {
		p.errorAt(diag.E0108, c.Span(opStart, c.Index()), fmt.Sprintf("expected `<` or `<=`, found `%s`", op),
			"expected a comparison", "write `"+example+"`, with spaces around the operator")
		return nil, false
	}
	if !p.operand(c, "a duration after `"+op+"`", example) {
		return nil, false
	}
	word, start := c.Word()
	d, ok := parseDuration(word)
	if !ok {
		p.errorAt(diag.E0108, c.Span(start, c.Index()), fmt.Sprintf("invalid duration `%s`", word),
			"expected milliseconds or seconds",
			"write a whole number of milliseconds (`500` or `500ms`) or seconds (`2s`)")
		return nil, false
	}
	return &ast.LatencyExpect{Max: d, Inclusive: op == "<="}, true
}

// parseDuration parses Int ["ms" | "s"]; a bare integer means milliseconds.
func parseDuration(s string) (time.Duration, bool) {
	unit := time.Millisecond
	switch {
	case strings.HasSuffix(s, "ms"):
		s = strings.TrimSuffix(s, "ms")
	case strings.HasSuffix(s, "s"):
		s, unit = strings.TrimSuffix(s, "s"), time.Second
	}
	if !isDigits(s) {
		return 0, false
	}
	n, err := strconv.ParseInt(s, 10, 64)
	if err != nil || n > math.MaxInt64/int64(unit) {
		return 0, false
	}
	return time.Duration(n) * unit, true
}

// expectBodyContains parses BodyContains "<string>".
func (p *parser) expectBodyContains(c *lexer.Cursor) (ast.Expect, bool) {
	const example = `EXPECT BodyContains "text"`
	if !p.operand(c, "a string after `BodyContains`", example) {
		return nil, false
	}
	if !p.quoted(c, "the text", example) {
		return nil, false
	}
	needle, ok := c.String(true)
	if !ok {
		return nil, false
	}
	return &ast.BodyContainsExpect{Needle: needle}, true
}

// expectJSONPath parses JsonPath "<path>" == <value>.
func (p *parser) expectJSONPath(c *lexer.Cursor) (ast.Expect, bool) {
	const example = `EXPECT JsonPath "user.name" == "Bret"`
	if !p.operand(c, "a path after `JsonPath`", example) {
		return nil, false
	}
	if !p.quoted(c, "the path", example) {
		return nil, false
	}
	path, ok := c.String(false)
	if !ok {
		return nil, false
	}
	e := &ast.JSONPathExpect{Path: literalText(&path), PathLoc: path.Loc}
	if !p.operand(c, "`==` after the path", example) {
		return nil, false
	}
	op, opStart := c.Word()
	if op != "==" {
		p.errorAt(diag.E0108, c.Span(opStart, c.Index()), fmt.Sprintf("expected `==`, found `%s`", op),
			"expected `==`", "write `"+example+"`; other comparisons are not supported yet")
		return nil, false
	}
	if !p.operand(c, "a JSON value after `==`", example) {
		return nil, false
	}
	e.Want, ok = p.jsonValue(c)
	return e, ok
}

// jsonValue parses String | Number | true | false | null | ${VAR}.
func (p *parser) jsonValue(c *lexer.Cursor) (ast.JSONValue, bool) {
	start := c.Index()
	if c.Peek() == '"' {
		s, ok := c.String(true)
		return ast.JSONValue{Loc: s.Loc, Kind: ast.JSONString, String: s}, ok
	}
	word, _ := c.Word()
	loc := c.Span(start, c.Index())
	v := ast.JSONValue{Loc: loc, Literal: word}
	switch {
	case word == "true" || word == "false":
		v.Kind = ast.JSONBool
		return v, true
	case word == "null":
		v.Kind = ast.JSONNull
		return v, true
	case isJSONNumber(word):
		v.Kind = ast.JSONNumber
		return v, true
	case strings.HasPrefix(word, "${"):
		end := c.Index()
		c.SetIndex(start)
		t, ok := c.Template(end)
		if !ok {
			return v, false
		}
		if ref, isRef := singleRef(&t); isRef {
			v.Kind, v.Literal, v.Var = ast.JSONVar, "", ref
			return v, true
		}
	}
	help := fmt.Sprintf("strings must be quoted: `\"%s\"`", word)
	switch lower := strings.ToLower(word); {
	case lower == "true" || lower == "false" || lower == "null":
		help = fmt.Sprintf("JSON literals are lowercase: `%s`", lower)
	case strings.ContainsAny(word[:1], "-0123456789"):
		help = fmt.Sprintf("JSON numbers have no leading zeros, `+` sign or trailing `.`; to compare with a string, quote it: `\"%s\"`", word)
	case strings.HasPrefix(word, "${"):
		help = "a bare reference must be the whole value; quote it to build a string: `\"" + word + "\"`"
	}
	p.errorAt(diag.E0108, loc, fmt.Sprintf("invalid JSON value `%s`", word), "not a JSON value", help)
	return v, false
}

// quoted reports E0108 unless the cursor is at a string literal.
func (p *parser) quoted(c *lexer.Cursor, what, example string) bool {
	if c.Peek() == '"' {
		return true
	}
	word, start := c.Word()
	p.errorAt(diag.E0108, c.Span(start, c.Index()), fmt.Sprintf("%s must be a quoted string", what),
		"expected `\"`", fmt.Sprintf("quote it: `\"%s\"`; for example `%s`", word, example))
	return false
}

// singleRef returns the reference if t is exactly one ${…}.
func singleRef(t *ast.Template) (*ast.VarRef, bool) {
	if len(t.Parts) != 1 {
		return nil, false
	}
	ref, ok := t.Parts[0].(*ast.VarRef)
	return ref, ok
}

// literalText concatenates the literal parts of t. It is used for strings
// read without interpolation, which hold only literals.
func literalText(t *ast.Template) string {
	var b strings.Builder
	for _, part := range t.Parts {
		if lit, ok := part.(*ast.Literal); ok {
			b.WriteString(lit.Text)
		}
	}
	return b.String()
}

func isDigits(s string) bool {
	if s == "" {
		return false
	}
	for i := 0; i < len(s); i++ {
		if s[i] < '0' || s[i] > '9' {
			return false
		}
	}
	return true
}

// isJSONNumber reports whether s matches the JSON number grammar:
// -?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)?
func isJSONNumber(s string) bool {
	s = strings.TrimPrefix(s, "-")
	i := 0
	digits := func() int {
		n := 0
		for i < len(s) && '0' <= s[i] && s[i] <= '9' {
			i++
			n++
		}
		return n
	}
	switch n := digits(); {
	case n == 0:
		return false
	case n > 1 && s[0] == '0':
		return false
	}
	if i < len(s) && s[i] == '.' {
		i++
		if digits() == 0 {
			return false
		}
	}
	if i < len(s) && (s[i] == 'e' || s[i] == 'E') {
		i++
		if i < len(s) && (s[i] == '+' || s[i] == '-') {
			i++
		}
		if digits() == 0 {
			return false
		}
	}
	return i == len(s)
}
