// Package frontend is the Phase 1 facade. Load parses and plans every
// discovered file in parallel and returns the Jobs together with all
// diagnostics.
//
// No request is sent until every file has been planned.
package frontend
