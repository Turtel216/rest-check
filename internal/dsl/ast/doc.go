// Package ast defines the syntax tree of a .rc file. Templates are kept
// unresolved here, variables are resolved later, in package plan.
//
// A File holds a slice of Tests so that multiple tests per file can be added
// later without changing the tree.
package ast
