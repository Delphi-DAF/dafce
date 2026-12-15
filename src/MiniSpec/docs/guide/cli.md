# Command Line

**🌍 Language: English | [Español](cli.es.md)**

[← Back to Guide](../GUIDE.md)

---

| Option | Description |
|--------|-------------|
| `-h, --help` | Show help |
| `-f, --filter <expr>` | Filter scenarios (see [Tags and Filtering](tags-filtering.md)) |
| `-t, --tags` | List all tags with counts |
| `-q, --query <expr>` | Show matching scenarios (without executing) |
| `-r, --reporter <spec>` | Reporter with options (see [Reporters](reporters.md)) |
| `--pause` | Wait for key at end |
| `--dry-run` | List the scenarios the run would execute, as skipped (`~`), without executing them or any hook |
| `--init` | Write a `MiniSpec.ini` with every option, and exit |
| `--stacktrace` | Show full stack trace on errors |
| `--strict-pending` | Treat pending specs as failures (exit code 1) |
| `--allow-undefined` | Undefined steps do not set the exit code (still counted and reported) |

> 💡 `--stacktrace` requires a stack trace library (JclDebug, MadExcept, EurekaLog).

An argument the run does not know is an error: the run stops before executing anything, with
`Error: Unknown option: --x. Use --help to see the options.` and exit code 1. Otherwise a mistyped
option, or a filter without its `-f`, would run the whole suite.

### What sets the exit code

A **failed** spec and an **undefined** step set it to 1; **pending** specs do not, unless you ask
with `--strict-pending`. An undefined step is one whose description matched no binding — an
unintentional omission, not work in progress — so it fails by default: otherwise renaming a step
definition would leave the suite green while that step never runs.

`--allow-undefined` is for a suite that marks a step undefined **on purpose**, which is the only way
to check that the steps after it are skipped. It releases the exit code and nothing else: the summary
line still counts the undefined steps and the reporter still marks them. A suite that needs it can
declare it itself with `MiniSpec.AllowUndefined(True)`, instead of relying on whoever launches it to
pass the flag.

## Examples

```bash
# Help
MyApp.exe -h

# Run only unit tests
MyApp.exe -f "@unit"

# See which scenarios match without executing
MyApp.exe -q "@integration"

# List all tags
MyApp.exe -t

# Run with JUnit output for CI
MyApp.exe -r junit:output=results.xml

# Real-time dashboard
MyApp.exe -r live:port=8080

# Multiple reporters simultaneously
MyApp.exe -r console -r junit:output=results.xml -r json:output=report.json
```

## Configuration File

MiniSpec reads `MiniSpec.ini` from the executable directory, if there is one, and never writes it: `--init` writes one with the defaults and every other option commented out. Every specs executable in that directory reads the same file.

Command line options **always take priority** over the file, except `base-filter`: every run applies it, and `-f` narrows it instead of replacing it. With `base-filter=~@slow`, `-f "@unit"` runs the `@unit` scenarios that are not `@slow`. The console report names the filters a run applies, and which come from the file:

```text
Filter: @unit
Base filter: ~@slow (MiniSpec.ini)
```

`filter` in the file is deprecated: `-f` replaces it, so it stops applying as soon as someone filters. Use `base-filter`. When it applies, the console report warns about it.

See [Reporters](reporters.md) for full INI syntax.

```ini
[minispec]
reporters=console,live
base-filter=~@slow
pause=true

[reporter.live]
port=8080
```

---

[← Reporters](reporters.md) | [Next: Nested Runs →](nested-runs.md)
