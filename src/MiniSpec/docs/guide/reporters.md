# Reporters

**🌍 Language: English | [Español](reporters.es.md)**

[← Back to Guide](../GUIDE.md)

---

Syntax: `-r <name>:<option1>=<value>,<option2>=<value>,...`

| Reporter | Options | Example |
|----------|---------|---------|
| `console` | *(none)* | `-r console` |
| `json` | `output=<file>` | `-r json:output=report.json` |
| `junit` | `output=<file>` | `-r junit:output=results.xml` |
| `gherkin` | `output=<dir>` | `-r gherkin:output=features/` |
| `live` | `port=<num>`, `wait=<ms>` | `-r live:port=8080,wait=5000` |

## Multiple Reporters

You can use multiple reporters in the same run by repeating the `-r` option:

```bash
# Console + JUnit for CI + JSON for analysis
MyApp.exe -r console -r junit:output=results.xml -r json:output=report.json
```

All reporters receive the same events and generate their output simultaneously.

## Filtering and feature suppression

When `-f` is used, reporters only output features that have at least one executed scenario. Features entirely filtered out are silently omitted — from the console, from the JUnit XML, from the JSON, and from the Gherkin files.

## JUnit Reporter

Generates XML in JUnit format for CI/CD integration. Compatible with GitHub Actions, GitLab CI, Jenkins, Azure DevOps.

Each scenario that ran, and each row of a Scenario Outline, is a test case. A failed or Undefined one
carries a `<failure>`, and a Pending one a `<skipped>`, whose message names the step that left it
so. A scenario that did not run, such as one the filter left out, is not listed.

Each hook that raised, of the suite or of a feature, is a test case with a `<failure>` that carries
the description of the hook and its message. Those of a feature go in its block, and those of the
suite in a block named after the suite. The attributes count the cases listed: `failures` takes the
failed and Undefined scenarios and the hooks, and `skipped` the Pending ones. `--allow-undefined`
and `--strict-pending` change the exit code, not the report. Cucumber, since 6.11, reports a Pending
scenario as a failure; MiniSpec keeps it as skipped, as its exit code does.

Each block carries the filter of the run as a `filter` property inside `<properties>`: the
`base-filter` and the `-f` combined, `(~@slow) and (@unit)` when there are both, without the exclusion
of `@skip` that every run applies. A run without a filter carries no properties.

Each block carries in `timestamp` when it started, to the second and without a time zone, as Ant
writes it: the root and the block of the suite, when the run started; the block of a feature, when
the feature started. Each block, but not the root, also carries in `hostname` the name of the
machine that ran it, the one `hostname` prints, or `localhost` when the system does not say.

## JSON Reporter

Each scenario, each row of a Scenario Outline and each Background carries a `status`: `pass`, `fail`,
`pending`, `undefined`, or `skip` when it did not run. Each step carries a `status` with the names of
Cucumber's JSON formatter, `passed`, `failed`, `skipped`, `pending` and `undefined`, and `success`,
true only for a step that passed. The root carries the totals: `passCount`, `failCount`, `skipCount`,
`pendingCount` and `undefinedCount`. It also carries the filter of the run in `filter`, combined as
in the JUnit report, and empty when the run had none. It dates the run with `timestamp`, when it
started, as in the JUnit report, and `completedAt`, when it ended.

## Live Reporter

By default waits 3 seconds for browser connection. Use `wait=0` to disable.

## Configuration File

MiniSpec reads `MiniSpec.ini` from the executable directory; `--init` writes one. A file that uses every section looks like this:

```ini
[minispec]
reporters=console,live
base-filter=~@slow
pause=true

[reporter.live]
port=8080
wait=3000

[reporter.junit]
output=results.xml
```

The `reporters` key accepts multiple reporter names separated by commas. Each reporter can have its own `[reporter.<name>]` section for options.

Reporters declared in `[reporter.X]` sections are automatically registered even if not listed in the `reporters` key. For example, the following is equivalent to `reporters=console,live`:

```ini
[minispec]
reporters=console

[reporter.live]
port=9000
```

> **Backward compatibility**: the old `reporter=` (singular) key is still read.

Command line options take priority over the file.

---

[← Dependency Injection](injection.md) | [Next: Command Line →](cli.md)
