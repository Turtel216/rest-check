package model

import "time"

// Exit codes of the restcheck process.
const (
	ExitOK          = 0   // every executed test passed
	ExitTestFailure = 1   // at least one test failed or errored
	ExitInputError  = 2   // usage or input error; no requests were sent unless --keep-going
	ExitInternal    = 3   // a bug in restcheck
	ExitInterrupted = 130 // SIGINT or SIGTERM
)

// Summary aggregates a whole run. Phase 4 builds it, and main turns it into
// the process exit code through ExitCode, so the exit-code policy lives in
// exactly one place.
type Summary struct {
	Total, Passed, Failed, Errored, Skipped int

	// InputErrors counts everything that makes the input unusable: usage
	// errors, error diagnostics, and warnings when --strict is set. Callers
	// fold --strict in here so that ExitCode needs no configuration.
	InputErrors int
	Warnings    int

	Interrupted bool // the run was stopped by SIGINT or SIGTERM
	Internal    bool // a bug was detected (for example a recovered panic)

	Duration time.Duration
}

// ExitCode returns the process exit code for the run. When several conditions
// apply the highest-priority one wins: 3 > 130 > 2 > 1 > 0.
func (s Summary) ExitCode() int {
	switch {
	case s.Internal:
		return ExitInternal
	case s.Interrupted:
		return ExitInterrupted
	case s.InputErrors > 0:
		return ExitInputError
	case s.Failed > 0 || s.Errored > 0:
		return ExitTestFailure
	default:
		return ExitOK
	}
}
