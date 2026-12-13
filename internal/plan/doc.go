// Package plan turns an AST plus the variable environment into immutable
// model.Jobs: it resolves templates, validates URLs and headers, checks body
// files, compiles expectations, runs lints and registers secrets.
//
// Planning performs no network I/O.
package plan
