# testdata

Fixtures shared by the test suites.

| Directory | Contents |
|---|---|
| `parser/` | `*.rc` inputs and `*.golden` files holding the AST dump and rendered diagnostics. Regenerate with `go test ./... -update`. |
| `render/` | Golden terminal (pretty and plain, `--no-timings`), JSON and JUnit output for fixed Reports. |
| `compat/` | The Haskell PoC examples. They must always parse and pass against the stub server, unchanged. |
| `e2e/` | One directory per scenario: `tests/*.rc`, `stub.json`, CLI args, expected stdout and exit code. |

No test may touch the public internet.
