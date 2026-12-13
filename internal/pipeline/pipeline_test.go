package pipeline

import (
	"bytes"
	"context"
	"strings"
	"testing"

	"go.uber.org/goleak"

	"github.com/Turtel216/rest-check/internal/cli"
	"github.com/Turtel216/rest-check/internal/model"
)

// TestMain fails the package if any test leaves a goroutine running, no
// goroutine may outlive Run.
func TestMain(m *testing.M) {
	goleak.VerifyTestMain(m)
}

func run(ctx context.Context, cfg *cli.Config) (model.Summary, string, string) {
	var stdout, stderr bytes.Buffer
	s := Run(ctx, cfg, Outputs{Stdout: &stdout, Stderr: &stderr})
	return s, stdout.String(), stderr.String()
}

func TestRunNoFilesExitsWithInputError(t *testing.T) {
	cfg := &cli.Config{Command: cli.CmdRun, Paths: []string{t.TempDir()}, Jobs: 1}
	s, stdout, stderr := run(context.Background(), cfg)
	if got := s.ExitCode(); got != model.ExitInputError {
		t.Errorf("exit code = %d, want %d", got, model.ExitInputError)
	}
	if !strings.Contains(stderr, "error: no test files found") {
		t.Errorf("stderr = %q", stderr)
	}
	if stdout != "" {
		t.Errorf("stdout = %q, want empty", stdout)
	}
}

func TestRunInterrupted(t *testing.T) {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	cfg := &cli.Config{Command: cli.CmdRun, Paths: []string{t.TempDir()}, Jobs: 1}
	s, _, _ := run(ctx, cfg)
	if got := s.ExitCode(); got != model.ExitInterrupted {
		t.Errorf("exit code = %d, want %d", got, model.ExitInterrupted)
	}
}
