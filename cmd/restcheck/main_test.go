package main

import (
	"bytes"
	"context"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func noEnv(string) string { return "" }

func exec(t *testing.T, args ...string) (code int, stdout, stderr string) {
	t.Helper()
	var out, errOut bytes.Buffer
	code = run(context.Background(), args, noEnv, &out, &errOut)
	return code, out.String(), errOut.String()
}

func TestNoTestFilesExits2(t *testing.T) {
	for _, cmd := range [][]string{{}, {"run"}, {"check"}} {
		args := append(slices.Clone(cmd), t.TempDir())
		code, _, stderr := exec(t, args...)
		if code != 2 {
			t.Errorf("%q: exit code = %d, want 2", args, code)
		}
		if !strings.Contains(stderr, "no test files found") {
			t.Errorf("%q: stderr = %q", args, stderr)
		}
	}
}

func TestNoArgsSearchesCurrentDirectory(t *testing.T) {
	t.Chdir(t.TempDir())
	code, _, stderr := exec(t)
	if code != 2 || !strings.Contains(stderr, `no test files found in "."`) {
		t.Errorf("exit code = %d, stderr = %q", code, stderr)
	}
}

func TestMissingPathExits2(t *testing.T) {
	code, _, stderr := exec(t, filepath.Join(t.TempDir(), "missing"))
	if code != 2 || !strings.Contains(stderr, "does not exist") {
		t.Errorf("exit code = %d, stderr = %q", code, stderr)
	}
}

func TestFoundFilesAreNotRunYet(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "a.rc"), []byte("GET http://localhost\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	if code, _, _ := exec(t, dir); code != 2 {
		t.Errorf("exit code = %d, want 2 until the parser exists", code)
	}
}

func TestUsageErrorExits2(t *testing.T) {
	code, stdout, stderr := exec(t, "--no-such-flag")
	if code != 2 || !strings.Contains(stderr, "unknown flag") || !strings.Contains(stderr, "usage:") {
		t.Errorf("exit code = %d, stderr = %q", code, stderr)
	}
	if stdout != "" {
		t.Errorf("stdout = %q, want empty", stdout)
	}
}

func TestVersion(t *testing.T) {
	code, stdout, _ := exec(t, "version")
	if code != 0 || !strings.HasPrefix(stdout, "restcheck ") {
		t.Errorf("exit code = %d, stdout = %q", code, stdout)
	}
}

func TestHelp(t *testing.T) {
	code, stdout, _ := exec(t, "--help")
	if code != 0 || !strings.Contains(stdout, "usage:") {
		t.Errorf("exit code = %d, stdout = %q", code, stdout)
	}
}

func TestInterruptedExits130(t *testing.T) {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	var out, errOut bytes.Buffer
	if code := run(ctx, []string{t.TempDir()}, noEnv, &out, &errOut); code != 130 {
		t.Errorf("exit code = %d, want 130", code)
	}
}
