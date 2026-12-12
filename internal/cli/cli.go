package cli

import (
	"bytes"
	"errors"
	"fmt"
	"runtime"
	"strings"

	"github.com/spf13/pflag"
)

// Command is the subcommand selected on the command line.
type Command uint8

// Subcommands.
const (
	CmdRun     Command = iota // run tests, the default
	CmdCheck                  // Phase 1 only: parse, resolve and lint, send nothing
	CmdVersion                // print version information
	CmdHelp                   // print usage
)

// EnvPrefix prefixes the environment variable that backs every flag:
// --max-body is also read from RESTCHECK_MAX_BODY.
const EnvPrefix = "RESTCHECK_"

// Config is the fully parsed command line. It is built once, in main, and is
// read-only afterwards. Packages other than pipeline receive the parts they
// need as plain option structs instead of importing cli.
type Config struct {
	Command Command
	Paths   []string // empty means the current directory

	Jobs      int  // maximum requests in flight
	Strict    bool // treat warnings as errors
	KeepGoing bool // run valid files even when other files have errors

	// Usage is the help text, for CmdHelp and for printing after a usage
	// error.
	Usage string
}

// UsageError is a problem with the command line. It maps to exit code 2.
type UsageError struct {
	Err   error
	Usage string // help text to print after the error
}

func (e *UsageError) Error() string { return e.Err.Error() }
func (e *UsageError) Unwrap() error { return e.Err }

// DefaultJobs is the default for --jobs.
func DefaultJobs() int { return min(16, 4*runtime.GOMAXPROCS(0)) }

// Parse parses args (without the program name). getenv looks up environment
// variables; tests pass a fake, main passes os.Getenv. Precedence is
// flag > environment variable > default.
func Parse(args []string, getenv func(string) string) (*Config, error) {
	cfg := &Config{Command: CmdRun}
	if len(args) > 0 {
		switch args[0] {
		case "run":
			args = args[1:]
		case "check":
			cfg.Command, args = CmdCheck, args[1:]
		case "version":
			cfg.Command, args = CmdVersion, args[1:]
		}
	}

	var dryRun bool
	fs := pflag.NewFlagSet("restcheck", pflag.ContinueOnError)
	fs.SortFlags = false
	fs.SetOutput(&bytes.Buffer{}) // all output goes through render
	fs.IntVarP(&cfg.Jobs, "jobs", "j", DefaultJobs(), "maximum number of requests in flight")
	fs.BoolVar(&cfg.Strict, "strict", false, "treat warnings as errors")
	fs.BoolVar(&cfg.KeepGoing, "keep-going", false, "run the valid files even if other files have errors")
	fs.BoolVarP(&dryRun, "dry-run", "n", false, "alias of the check command")
	cfg.Usage = usage(fs)

	fail := func(err error) (*Config, error) { return nil, &UsageError{Err: err, Usage: cfg.Usage} }

	if err := fs.Parse(args); err != nil {
		if errors.Is(err, pflag.ErrHelp) {
			cfg.Command = CmdHelp
			return cfg, nil
		}
		return fail(err)
	}
	if err := applyEnv(fs, getenv); err != nil {
		return fail(err)
	}
	cfg.Paths = fs.Args()

	if dryRun && cfg.Command == CmdRun {
		cfg.Command = CmdCheck
	}
	if cfg.Command == CmdVersion && len(cfg.Paths) > 0 {
		return fail(fmt.Errorf("version takes no arguments"))
	}
	if cfg.Jobs < 1 {
		return fail(fmt.Errorf("--jobs must be at least 1, got %d", cfg.Jobs))
	}
	return cfg, nil
}

// applyEnv sets every flag that was not given on the command line from its
// RESTCHECK_* environment variable, if that is set and non-empty.
func applyEnv(fs *pflag.FlagSet, getenv func(string) string) error {
	var errs []error
	fs.VisitAll(func(f *pflag.Flag) {
		if f.Changed {
			return
		}
		name := EnvVar(f.Name)
		v := getenv(name)
		if v == "" {
			return
		}
		if err := fs.Set(f.Name, v); err != nil {
			errs = append(errs, fmt.Errorf("invalid value %q for %s: %w", v, name, err))
		}
	})
	return errors.Join(errs...)
}

// EnvVar returns the environment variable that backs the flag with the given
// long name, for example RESTCHECK_KEEP_GOING for keep-going.
func EnvVar(flag string) string {
	return EnvPrefix + strings.ToUpper(strings.ReplaceAll(flag, "-", "_"))
}

func usage(fs *pflag.FlagSet) string {
	return `usage:
  restcheck [run] [flags] <path>...    run tests (default command)
  restcheck check [flags] <path>...    parse, resolve and lint; send nothing
  restcheck version                    print version information

Paths may be files or directories; directories are searched recursively
for *.rc files. With no path, the current directory is used.

flags:
` + fs.FlagUsages() + `
Every flag can also be set with an environment variable, for example
RESTCHECK_JOBS=8. A flag on the command line takes precedence.
`
}
