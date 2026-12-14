package pipeline

import (
	"context"
	"io"
	"time"

	"github.com/Turtel216/rest-check/internal/cli"
	"github.com/Turtel216/rest-check/internal/diag"
	"github.com/Turtel216/rest-check/internal/frontend"
	"github.com/Turtel216/rest-check/internal/model"
	"github.com/Turtel216/rest-check/internal/render"
)

// Outputs are the streams the renderer owns for the duration of a run.
type Outputs struct {
	Stdout, Stderr io.Writer
}

// Run executes cfg's run or check command and returns the run's Summary. Its
// ExitCode is the process exit code. Cancelling ctx (SIGINT, SIGTERM) marks
// the run as interrupted.
//
// Phase 1 is a barrier, every file is loaded before anything is sent.
func Run(ctx context.Context, cfg *cli.Config, out Outputs) model.Summary {
	start := time.Now()
	jobs, diags := frontend.Load(ctx, frontend.Options{Paths: cfg.Paths})

	r := render.New(out.Stdout, out.Stderr)
	r.Diagnostics(diags, nil)

	sum := model.Summary{
		Total:       len(jobs),
		InputErrors: diag.CountBlocking(diags, cfg.Strict),
		Warnings:    diag.CountSeverity(diags, diag.Warning),
		Interrupted: ctx.Err() != nil,
	}
	sum.Duration = time.Since(start)
	return r.Finish(sum)
}
