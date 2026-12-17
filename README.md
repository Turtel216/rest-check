# rest-check

`rest-check` is a declarative CLI tool for testing and validating REST APIs, in the terminal and
in CI. 

> **Status:** This project is still in early development. Its initial proof of concept Haskell implementation can be found [here](https://github.com/Turtel216/rest-check-hs).

```text
# tests/users/get.rc
GET ${BASE_URL}/users/1
Header: Accept: application/json

EXPECT Status 200
EXPECT Latency < 500
EXPECT JsonPath "username" == "Bret"
```

```console
$ restcheck tests/
```

## Install

```sh
go install github.com/Turtel216/rest-check/cmd/restcheck@latest
```

## Usage

```text
restcheck [run] [flags] <path>...    run tests (default command)
restcheck check [flags] <path>...    parse, resolve and lint; send nothing
restcheck version
```

Directories are searched recursively for `*.rc` files. Run
`restcheck --help` for the flags; each flag can also be set through a
`RESTCHECK_*` environment variable, for example `RESTCHECK_JOBS=8`.

| Exit code | Meaning |
|---|---|
| `0` | every test passed |
| `1` | at least one test failed or errored |
| `2` | usage or input error; no requests were sent |
| `3` | internal error (please report it) |
| `130` | interrupted |
