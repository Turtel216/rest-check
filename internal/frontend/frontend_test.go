package frontend

import (
	"context"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/Turtel216/rest-check/internal/diag"
)

func TestLoadNoFiles(t *testing.T) {
	dir := t.TempDir()
	jobs, ds := Load(context.Background(), Options{Paths: []string{dir}})
	if len(jobs) != 0 {
		t.Errorf("got %d jobs, want 0", len(jobs))
	}
	if len(ds) != 1 || ds[0].Severity != diag.Error || !strings.Contains(ds[0].Message, "no test files found") {
		t.Fatalf("diagnostics = %+v", ds)
	}
	if !strings.Contains(ds[0].Message, dir) {
		t.Errorf("message %q does not name the searched path", ds[0].Message)
	}
}

func TestLoadMissingPathReportsOnlyThePath(t *testing.T) {
	_, ds := Load(context.Background(), Options{Paths: []string{filepath.Join(t.TempDir(), "nope")}})
	if len(ds) != 1 || !strings.Contains(ds[0].Message, "does not exist") {
		t.Errorf("diagnostics = %+v", ds)
	}
}

func TestLoadFilesFoundIsNotYetRunnable(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "a.rc"), []byte("GET http://x\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	jobs, ds := Load(context.Background(), Options{Paths: []string{dir}})
	if len(jobs) != 0 || !diag.HasErrors(ds, false) {
		t.Errorf("jobs = %d, diagnostics = %+v; want an error until the parser exists", len(jobs), ds)
	}
}
