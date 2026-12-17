package diag

// Diagnostic codes. Every code is listed in Codes and must
// have a golden test.
const (
	E0001 = "E0001" // cannot read file
	E0101 = "E0101" // missing request line, or the request line is not first
	E0102 = "E0102" // unknown HTTP method
	E0103 = "E0103" // undefined variable
	E0104 = "E0104" // malformed Header: line, or CR/LF in a header value
	E0105 = "E0105" // multiple body definitions
	E0106 = "E0106" // body or upload file not found or not readable
	E0107 = "E0107" // unknown, misplaced, or reserved directive
	E0108 = "E0108" // invalid expectation syntax or literal
	E0109 = "E0109" // invalid JSON path
	E0110 = "E0110" // invalid URL
	E0111 = "E0111" // unterminated or malformed string literal or ${…}
	E0112 = "E0112" // malformed bODY, FORM or FILE line
	W0201 = "W0201" // body looks like JSON but no Content-Type is set
	W0202 = "W0202" // body on a GET or HEAD request
	W0203 = "W0203" // test has no expectations
	W0204 = "W0204" // literal credential in a sensitive header
	W0205 = "W0205" // deprecated flag
	W0206 = "W0206" // BodyContains or JsonPath on a HEAD request

	I0301 = "I0301" // latency assertions combined with --jobs > 1
)

// CodeInfo describes one diagnostic code.
type CodeInfo struct {
	Code     string
	Severity Severity
	Summary  string
}

// Codes returns the registry of every diagnostic code. It returns a fresh slice, so callers may modify it.
func Codes() []CodeInfo {
	return []CodeInfo{
		{E0001, Error, "cannot read file"},
		{E0101, Error, "missing request line, or the request line is not first"},
		{E0102, Error, "unknown HTTP method"},
		{E0103, Error, "undefined variable"},
		{E0104, Error, "malformed Header: line, or CR/LF in a header value"},
		{E0105, Error, "multiple body definitions"},
		{E0106, Error, "body or upload file not found or not readable"},
		{E0107, Error, "unknown, misplaced, or reserved directive"},
		{E0108, Error, "invalid expectation syntax or literal"},
		{E0109, Error, "invalid JSON path"},
		{E0110, Error, "invalid URL"},
		{E0111, Error, "unterminated or malformed string literal or ${…}"},
		{E0112, Error, "malformaed BODY, FORM, or FILE line"},
		{W0201, Warning, "body looks like JSON but no Content-Type is set"},
		{W0202, Warning, "body on a GET or HEAD request"},
		{W0203, Warning, "test has no expectations"},
		{W0204, Warning, "literal credential in a sensitive header"},
		{W0205, Warning, "deprecated flag"},
		{W0206, Warning, "BodyContains or JsonPath on a HEAD request"},
		{I0301, Note, "latency assertions combined with --jobs > 1"},
	}
}
