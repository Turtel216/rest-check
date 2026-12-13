// Package parser builds an ast.File from lexed lines.
//
// It is a hand-written, line-driven recursive descent parser with error
// recovery. After an error it resumes at the next line.
package parser
