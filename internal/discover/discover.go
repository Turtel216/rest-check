package discover

import (
	"cmp"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/Turtel216/rest-check/internal/diag"
)

// Ext is the file extension of test files.
const Ext = ".rc"

// File is one discovered test file.
type File struct {
	// Path is the operating-system path used to open the file.
	Path string
	// Name is the slash-separated display name.
	Name string
}

// Files expands paths into the test files to run, sorted by Name and then by
// Path. An empty paths slice means the current directory.
//
// Directories are walked recursively and contribute every *.rc file, hidden
// directories and node_modules are skipped, except when named directly. A
// file argument is used as given, whatever its extension. A file reached
// through more than one argument is listed once.
//
// Problems with the arguments are returned as error diagnostics, the files
// that could be found are returned alongside them.
func Files(paths []string) ([]File, []diag.Diagnostic) {
	if len(paths) == 0 {
		paths = []string{"."}
	}
	var (
		files []File
		diags []diag.Diagnostic
		seen  = make(map[string]bool)
	)
	add := func(f File) {
		key, err := filepath.Abs(f.Path)
		if err != nil {
			key = filepath.Clean(f.Path)
		}
		if !seen[key] {
			seen[key] = true
			files = append(files, f)
		}
	}
	for _, root := range paths {
		info, err := os.Stat(root)
		if err != nil {
			diags = append(diags, pathError(root, err))
			continue
		}
		if !info.IsDir() {
			add(File{Path: root, Name: filepath.ToSlash(filepath.Clean(root))})
			continue
		}
		diags = append(diags, walk(root, add)...)
	}
	slices.SortFunc(files, func(a, b File) int {
		return cmp.Or(strings.Compare(a.Name, b.Name), strings.Compare(a.Path, b.Path))
	})
	return files, diags
}

func walk(root string, add func(File)) []diag.Diagnostic {
	var diags []diag.Diagnostic
	// The callback never returns an error other than fs.SkipDir, so WalkDir
	// itself cannot fail; problems are collected as diagnostics instead.
	_ = filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			diags = append(diags, pathError(path, err))
			return nil // WalkDir skips the unreadable directory by itself
		}
		if d.IsDir() {
			if path != root && skipDir(d.Name()) {
				return fs.SkipDir
			}
			return nil
		}
		if filepath.Ext(path) != Ext {
			return nil
		}
		rel, err := filepath.Rel(root, path)
		if err != nil { // cannot happen: path is below root
			rel = path
		}
		add(File{Path: path, Name: filepath.ToSlash(rel)})
		return nil
	})
	return diags
}

func skipDir(name string) bool {
	return name == "node_modules" || (len(name) > 1 && name[0] == '.')
}

func pathError(path string, err error) diag.Diagnostic {
	msg := fmt.Sprintf("cannot read %q: %v", path, unwrapPathError(err))
	if errors.Is(err, fs.ErrNotExist) {
		msg = fmt.Sprintf("path %q does not exist", path)
	}
	return diag.Diagnostic{Severity: diag.Error, Message: msg}
}

// unwrapPathError drops the "op path:" prefix of an *fs.PathError, because
// the message already names the path.
func unwrapPathError(err error) error {
	var pe *fs.PathError
	if errors.As(err, &pe) {
		return pe.Err
	}
	return err
}
