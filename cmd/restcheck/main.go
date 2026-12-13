// Command restcheck runs declarative REST API tests written in .rc files.
//
// This file only wires the program together. It is the one place that calls
// os.Exit.
package main

import (
	"context"
	"errors"
	"io"
	"os"
	"os/signal"
	"runtime/debug"
	"syscall"

	"github.com/Turtel216/rest-check/internal/cli"
	"github.com/Turtel216/rest-check/internal/model"
	"github.com/Turtel216/rest-check/internal/pipeline"
	"github.com/Turtel216/rest-check/internal/render"
)

// Set at link time by goreleaser: -X main.version=… -X main.commit=…
var (
	version = ""
	commit  = ""
)

func main() {
	// The first SIGINT or SIGTERM cancels the run so that partial results
	// can be flushed. Stopping the notification right after restores the
	// default handler, so a second signal kills the process immediately.
	ctx, stop := signal.NotifyContext(context.Background(), os.Interrupt, syscall.SIGTERM)
	context.AfterFunc(ctx, stop)

	code := run(ctx, os.Args[1:], os.Getenv, os.Stdout, os.Stderr)
	stop()
	os.Exit(code)
}

// run is main without the process-level concerns, so tests can call it.
func run(ctx context.Context, args []string, getenv func(string) string, stdout, stderr io.Writer) (code int) {
	info := buildInfo()
	defer func() {
		if v := recover(); v != nil {
			render.InternalError(stderr, v, debug.Stack(), info)
			code = model.ExitInternal
		}
	}()

	cfg, err := cli.Parse(args, getenv)
	if err != nil {
		var ue *cli.UsageError
		if errors.As(err, &ue) {
			render.UsageError(stderr, ue.Err, ue.Usage)
			return model.ExitInputError
		}
		panic(err) // Parse returns only usage errors, anything else is a bug
	}

	switch cfg.Command {
	case cli.CmdVersion:
		render.Version(stdout, info)
		return model.ExitOK
	case cli.CmdHelp:
		render.Text(stdout, cfg.Usage)
		return model.ExitOK
	default:
		return pipeline.Run(ctx, cfg, pipeline.Outputs{Stdout: stdout, Stderr: stderr}).ExitCode()
	}
}

// buildInfo prefers the linker-provided version and falls back to the module
// version that `go install @vX` records.
func buildInfo() render.BuildInfo {
	b := render.BuildInfo{Version: version, Commit: commit}
	if b.Version != "" {
		return b
	}
	b.Version = "dev"
	if bi, ok := debug.ReadBuildInfo(); ok && bi.Main.Version != "" && bi.Main.Version != "(devel)" {
		b.Version = bi.Main.Version
	}
	return b
}
