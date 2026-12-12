package cli

import (
	"errors"
	"slices"
	"strings"
	"testing"
)

func env(kv ...string) func(string) string {
	m := make(map[string]string)
	for i := 0; i+1 < len(kv); i += 2 {
		m[kv[i]] = kv[i+1]
	}
	return func(k string) string { return m[k] }
}

func mustParse(t *testing.T, getenv func(string) string, args ...string) *Config {
	t.Helper()
	cfg, err := Parse(args, getenv)
	if err != nil {
		t.Fatalf("Parse(%q) error: %v", args, err)
	}
	return cfg
}

func TestParseCommands(t *testing.T) {
	tests := []struct {
		args      []string
		wantCmd   Command
		wantPaths []string
	}{
		{nil, CmdRun, nil},
		{[]string{"tests/"}, CmdRun, []string{"tests/"}},
		{[]string{"run", "a.rc", "b/"}, CmdRun, []string{"a.rc", "b/"}},
		{[]string{"check", "tests/"}, CmdCheck, []string{"tests/"}},
		{[]string{"-n", "tests/"}, CmdCheck, []string{"tests/"}},
		{[]string{"--dry-run", "tests/"}, CmdCheck, []string{"tests/"}},
		{[]string{"version"}, CmdVersion, nil},
		{[]string{"--help"}, CmdHelp, nil},
		{[]string{"run", "check"}, CmdRun, []string{"check"}}, // a directory named check
		{[]string{"tests/", "--strict"}, CmdRun, []string{"tests/"}},
	}
	for _, tt := range tests {
		cfg := mustParse(t, env(), tt.args...)
		if cfg.Command != tt.wantCmd || !slices.Equal(cfg.Paths, tt.wantPaths) {
			t.Errorf("Parse(%q) = command %d paths %q, want %d %q",
				tt.args, cfg.Command, cfg.Paths, tt.wantCmd, tt.wantPaths)
		}
	}
}

func TestParseDefaults(t *testing.T) {
	cfg := mustParse(t, env())
	if cfg.Jobs != DefaultJobs() || cfg.Strict || cfg.KeepGoing {
		t.Errorf("defaults = %+v", cfg)
	}
	if d := DefaultJobs(); d < 1 || d > 16 {
		t.Errorf("DefaultJobs() = %d, want 1..16", d)
	}
	if !strings.Contains(cfg.Usage, "--jobs") {
		t.Error("usage text does not list --jobs")
	}
}

func TestParsePrecedence(t *testing.T) {
	e := env("RESTCHECK_JOBS", "8", "RESTCHECK_STRICT", "true", "RESTCHECK_KEEP_GOING", "1")

	cfg := mustParse(t, e)
	if cfg.Jobs != 8 || !cfg.Strict || !cfg.KeepGoing {
		t.Errorf("env not applied: %+v", cfg)
	}

	cfg = mustParse(t, e, "-j", "2", "--strict=false")
	if cfg.Jobs != 2 || cfg.Strict {
		t.Errorf("flags must win over env: %+v", cfg)
	}
}

func TestParseErrors(t *testing.T) {
	tests := []struct {
		name   string
		args   []string
		getenv func(string) string
		want   string
	}{
		{"unknown flag", []string{"--nope"}, env(), "unknown flag"},
		{"bad int", []string{"-j", "x"}, env(), "invalid argument"},
		{"zero jobs", []string{"-j", "0"}, env(), "at least 1"},
		{"bad env", nil, env("RESTCHECK_JOBS", "many"), "RESTCHECK_JOBS"},
		{"version args", []string{"version", "x"}, env(), "no arguments"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			_, err := Parse(tt.args, tt.getenv)
			var ue *UsageError
			if !errors.As(err, &ue) {
				t.Fatalf("error = %v, want *UsageError", err)
			}
			if !strings.Contains(err.Error(), tt.want) {
				t.Errorf("error = %q, want it to contain %q", err, tt.want)
			}
			if ue.Usage == "" {
				t.Error("UsageError carries no usage text")
			}
		})
	}
}

func TestEnvVar(t *testing.T) {
	if got := EnvVar("max-per-host"); got != "RESTCHECK_MAX_PER_HOST" {
		t.Errorf("EnvVar = %q", got)
	}
}
