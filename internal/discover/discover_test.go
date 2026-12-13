package discover

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/Turtel216/rest-check/internal/diag"
)

// tree creates the given files (slash-separated, relative) under a new
// temporary directory and returns that directory.
func tree(t *testing.T, files ...string) string {
	t.Helper()
	root := t.TempDir()
	for _, f := range files {
		p := filepath.Join(root, filepath.FromSlash(f))
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte("GET http://x\n"), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func names(fs []File) []string {
	out := make([]string, len(fs))
	for i, f := range fs {
		out[i] = f.Name
	}
	return out
}

func assertNoDiags(t *testing.T, ds []diag.Diagnostic) {
	t.Helper()
	for i := range ds {
		t.Errorf("unexpected diagnostic: %s", ds[i].Message)
	}
}

func assertNames(t *testing.T, got []File, want ...string) {
	t.Helper()
	g := names(got)
	if strings.Join(g, "\n") != strings.Join(want, "\n") {
		t.Errorf("names = %q, want %q", g, want)
	}
}

func TestFilesWalksRecursivelyAndSorts(t *testing.T) {
	root := tree(t,
		"users/put.rc",
		"users/get.rc",
		"a.rc",
		"orders/list.rc",
		"users/notes.txt",
		"README.md",
	)
	files, ds := Files([]string{root})
	assertNoDiags(t, ds)
	assertNames(t, files, "a.rc", "orders/list.rc", "users/get.rc", "users/put.rc")
	if want := filepath.Join(root, "users", "get.rc"); files[2].Path != want {
		t.Errorf("Path = %q, want %q", files[2].Path, want)
	}
}

func TestFilesSkipsHiddenDirsAndNodeModules(t *testing.T) {
	root := tree(t,
		"keep.rc",
		".git/x.rc",
		".cache/deep/y.rc",
		"node_modules/pkg/z.rc",
		"sub/node_modules/z.rc",
		"sub/.hidden.rc", // hidden files are kept; only directories are skipped
	)
	files, ds := Files([]string{root})
	assertNoDiags(t, ds)
	assertNames(t, files, "keep.rc", "sub/.hidden.rc")
}

func TestFilesHiddenRootIsWalked(t *testing.T) {
	root := tree(t, ".config/a.rc")
	files, ds := Files([]string{filepath.Join(root, ".config")})
	assertNoDiags(t, ds)
	assertNames(t, files, "a.rc")
}

func TestFilesFileArgument(t *testing.T) {
	root := tree(t, "x/get.rc", "x/notes.txt")
	arg := filepath.Join(root, "x", "notes.txt")
	files, ds := Files([]string{arg})
	assertNoDiags(t, ds)
	assertNames(t, files, filepath.ToSlash(arg))
}

func TestFilesDeduplicates(t *testing.T) {
	root := tree(t, "users/get.rc")
	files, ds := Files([]string{root, filepath.Join(root, "users"), filepath.Join(root, "users", "get.rc")})
	assertNoDiags(t, ds)
	if len(files) != 1 {
		t.Errorf("got %d files, want 1: %q", len(files), names(files))
	}
}

func TestFilesDefaultsToCurrentDirectory(t *testing.T) {
	root := tree(t, "a.rc", "b/c.rc")
	t.Chdir(root)
	files, ds := Files(nil)
	assertNoDiags(t, ds)
	assertNames(t, files, "a.rc", "b/c.rc")
}

func TestFilesEmptyDirectory(t *testing.T) {
	files, ds := Files([]string{t.TempDir()})
	assertNoDiags(t, ds)
	if len(files) != 0 {
		t.Errorf("got %q, want no files", names(files))
	}
}

func TestFilesMissingPath(t *testing.T) {
	root := tree(t, "a.rc")
	missing := filepath.Join(root, "nope")
	files, ds := Files([]string{missing, root})
	assertNames(t, files, "a.rc")
	if len(ds) != 1 {
		t.Fatalf("got %d diagnostics, want 1", len(ds))
	}
	d := ds[0]
	if d.Severity != diag.Error || !strings.Contains(d.Message, "does not exist") || !strings.Contains(d.Message, missing) {
		t.Errorf("diagnostic = %+v", d)
	}
}
