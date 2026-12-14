package ast

import (
	"time"

	"github.com/Turtel216/rest-check/internal/source"
)

// Node is implemented by every node of the tree. Loc fields hold the span
// of the node's source text, without a trailing comment.
type Node interface {
	Span() source.Span
}

// File is the syntax tree of one .rc file.
type File struct {
	Name  string // display name, as in source.Pos.File
	Tests []*Test
}

// Test is one request together with its expectations.
type Test struct {
	Request Request
	Headers []Header
	Body    Body // nil when the test has no body
	Expects []Expect
}

// Request is the request line.
type Request struct {
	Loc       source.Span
	Method    string
	MethodLoc source.Span
	URL       Template
}

func (n *Request) Span() source.Span { return n.Loc }

// Header is a Header: Name: Value line.
type Header struct {
	Loc     source.Span
	Name    string // as written, names are compared case-insensitively later
	NameLoc source.Span
	Value   Template
}

// Span implements Node.
func (n *Header) Span() source.Span { return n.Loc }

// Template is text that may contain ${VAR} references. It stays unresolved
// in the AST, package plan resolves it.
type Template struct {
	Loc   source.Span
	Parts []Part // adjacent literals are merged, empty for ""
}

func (t *Template) Span() source.Span { return t.Loc }

// IsLiteral reports whether t contains no variable reference.
func (t *Template) IsLiteral() bool {
	for _, p := range t.Parts {
		if _, ok := p.(*Literal); !ok {
			return false
		}
	}
	return true
}

// Part is a piece of a Template: a *Literal or a *VarRef.
type Part interface {
	Node
	part()
}

// Literal is literal text in a Template, with escapes already decoded.
type Literal struct {
	Loc  source.Span
	Text string
}

// VarRef is a ${NAME} or ${NAME:-default} reference.
type VarRef struct {
	Loc        source.Span
	Name       string
	Default    string // literal text, not interpolated further
	HasDefault bool
}

// Span implements Node.
func (n *Literal) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *VarRef) Span() source.Span { return n.Loc }

func (*Literal) part() {}
func (*VarRef) part()  {}

// Body is the request body: *InlineBody, *FileBody or *FormBody.
type Body interface {
	Node
	body()
}

// InlineBody is a BODY section followed by literal lines.
type InlineBody struct {
	Loc  source.Span // from BODY to the end of the last body line
	Text Template    // lines joined with \n; leading and trailing blank lines removed
}

// FileBody is BODY @path.
type FileBody struct {
	Loc  source.Span
	Path Template
}

// FormBody is a run of FORM and FILE lines.
type FormBody struct {
	Loc   source.Span // from the first item to the last
	Items []FormItem
}

// Span implements Node.
func (n *InlineBody) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *FileBody) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *FormBody) Span() source.Span { return n.Loc }

func (*InlineBody) body() {}
func (*FileBody) body()   {}
func (*FormBody) body()   {}

// FormItem is a *FormField or a *FormFile.
type FormItem interface {
	Node
	formItem()
}

// FormField is FORM key=value.
type FormField struct {
	Loc    source.Span
	Key    string
	KeyLoc source.Span
	Value  Template
}

// FormFile is FILE key=@path [type=…] [filename=…].
type FormFile struct {
	Loc    source.Span
	Key    string
	KeyLoc source.Span
	Path   Template
	Attrs  []PartAttr
}

// PartAttr is a type=… or filename=… attribute of a FILE line.
type PartAttr struct {
	Loc   source.Span
	Name  string // "type" or "filename"
	Value Template
}

// Span implements Node.
func (n *FormField) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *FormFile) Span() source.Span { return n.Loc }

func (*FormField) formItem() {}
func (*FormFile) formItem()  {}

// Expect is an EXPECT line: *StatusExpect, *LatencyExpect,
// *BodyContainsExpect or *JSONPathExpect.
type Expect interface {
	Node
	expect()
}

// StatusExpect is EXPECT Status <code>.
type StatusExpect struct {
	Loc  source.Span
	Code int
}

// LatencyExpect is EXPECT Latency < <duration> (or <=).
type LatencyExpect struct {
	Loc       source.Span
	Max       time.Duration
	Inclusive bool // <= rather than <
}

// BodyContainsExpect is EXPECT BodyContains "<string>".
type BodyContainsExpect struct {
	Loc    source.Span
	Needle Template
}

// JSONPathExpect is EXPECT JsonPath "<path>" == <value>. The path is not
// interpolated and is compiled later, in package plan.
type JSONPathExpect struct {
	Loc     source.Span
	Path    string
	PathLoc source.Span
	Want    JSONValue
}

// Span implements Node.
func (n *StatusExpect) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *LatencyExpect) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *BodyContainsExpect) Span() source.Span { return n.Loc }

// Span implements Node.
func (n *JSONPathExpect) Span() source.Span { return n.Loc }

func (*StatusExpect) expect()       {}
func (*LatencyExpect) expect()      {}
func (*BodyContainsExpect) expect() {}
func (*JSONPathExpect) expect()     {}

// JSONKind is the kind of a JSONValue.
type JSONKind uint8

// JSON value kinds.
const (
	JSONString JSONKind = iota // String holds the (interpolated) string
	JSONNumber                 // Literal holds the number as written
	JSONBool                   // Literal is "true" or "false"
	JSONNull                   // Literal is "null"
	JSONVar                    // Var is a bare ${N}, parsed as a JSON literal after interpolation
)

// JSONValue is the expected value of a JsonPath expectation.
type JSONValue struct {
	Loc     source.Span
	Kind    JSONKind
	String  Template
	Literal string
	Var     *VarRef
}

// Span implements Node.
func (n *JSONValue) Span() source.Span { return n.Loc }
