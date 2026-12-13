package model

import "github.com/Turtel216/rest-check/internal/source"

// Job is a fully resolved, immutable, executable test: the output of Phase 1.
// It is never modified after Phase 1 returns.
type Job struct {
	ID   int        // index in sorted discovery order; defines output order
	Name string     // relative path with '/' separators, e.g. "users/get.rc"
	Pos  source.Pos // the request line
}
