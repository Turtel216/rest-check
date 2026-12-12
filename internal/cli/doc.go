// Package cli turns command-line flags and RESTCHECK_* environment
// variables into a Config, and detects CI and TTY mode.
//
// Precedence is flag > environment variable > default.
package cli
