package model

import "testing"

func TestSummaryExitCode(t *testing.T) {
	tests := []struct {
		name string
		s    Summary
		want int
	}{
		{"empty run", Summary{}, ExitOK},
		{"all passed", Summary{Total: 3, Passed: 3}, ExitOK},
		{"warnings alone are fine", Summary{Total: 1, Passed: 1, Warnings: 2}, ExitOK},
		{"skipped alone is fine", Summary{Total: 2, Passed: 1, Skipped: 1}, ExitOK},
		{"a failure", Summary{Total: 2, Passed: 1, Failed: 1}, ExitTestFailure},
		{"an error", Summary{Total: 2, Passed: 1, Errored: 1}, ExitTestFailure},
		{"input error", Summary{InputErrors: 1}, ExitInputError},
		{"input error beats failure", Summary{Failed: 1, InputErrors: 1}, ExitInputError},
		{"interrupt beats input error", Summary{InputErrors: 1, Interrupted: true}, ExitInterrupted},
		{"interrupt beats failure", Summary{Failed: 1, Interrupted: true}, ExitInterrupted},
		{"internal beats everything", Summary{Failed: 1, InputErrors: 1, Interrupted: true, Internal: true}, ExitInternal},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := tt.s.ExitCode(); got != tt.want {
				t.Errorf("ExitCode() = %d, want %d", got, tt.want)
			}
		})
	}
}
