#!/usr/bin/env python3
"""Runs, on this machine, the build job of this repository's docs-site workflow over a tree taken
from git: what CI will run when that commit reaches main.

WHY THIS EXISTS
---------------
publish-docs runs only on a push to main, and main moves only when a release is published.
So whatever breaks the site on a release branch -- a dead link, a stale generated partial --
surfaces after the release is public, as a deploy that does not happen. Measured 2026-10-26:
v2.0.0 went out with a dead link that had been there since 2026-09-16 and a package whose
case git never recorded, and the site stayed on the previous version until two more commits
reached main. `eng/release.ps1 publish` runs this before it merges.

WHY THE JOB'S `if:` IS READ
---------------------------
A repository that inherits this one by merge inherits the workflow too, with an `if:` that keeps
the job from running anywhere but here. Running its steps there checks a site nobody deploys, and
a stale generated file then blocks a release over nothing. So a job whose `if:` compares
`github.repository` is evaluated against this clone's origin, as Actions would -- the comparison
ignores case -- and when it does not hold, nothing runs (exit code 3). Any other `if:` only CI
can evaluate: the steps run, and the output says so.

WHY THE STEPS ARE READ FROM THE WORKFLOW
----------------------------------------
A hand-written list stops matching the day the workflow gains a step, and it fails in the
direction of not looking. So the steps are the `run:` steps of the workflow's `build` job, in
order, with the job's and the step's `env`. The `uses:` steps -- checkout, Quarto setup, the
Pages upload -- are what this machine already is, or what only CI can do; they are listed as
skipped, not dropped in silence.

WHY THE TREE COMES FROM GIT
---------------------------
CI checks out what git records. A working tree on a case-insensitive disk can hold a name git
does not, and `git archive` honours export-ignore, which leaves docs/ out. So the tree is the
revision written out through a throwaway index with `checkout-index`.

    python3 eng/check-site.py [--rev HEAD] [--keep]

Exit codes: 0 every step passed, 1 a step failed, 2 it could not run (no workflow at that
revision, a tool missing), 3 the job does not run in this repository.
"""
import argparse
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import time

import yaml

ROOT = pathlib.Path(__file__).resolve().parent.parent
WORKFLOW = ".github/workflows/publish-docs.yml"
JOB = "build"
REPOSITORY_CONDITION = re.compile(r"^github\.repository\s*(==|!=)\s*'([^']*)'$")


def git(repo, *args, env=None):
    return subprocess.run(["git", "-C", str(repo), *args], capture_output=True, text=True, env=env)


def origin_repository(repo):
    """owner/name of the origin remote when it is on GitHub, or None."""
    url = git(repo, "remote", "get-url", "origin").stdout.strip()
    m = re.search(r"github\.com[:/]([^/]+/[^/]+?)(?:\.git)?/?$", url)
    return m.group(1) if m else None


def runs_here(condition, repository):
    """Whether a job with that if: runs in that repository: True or False when the if: compares
    github.repository, None when it is any other expression or the repository is unknown."""
    text = condition.strip()
    if text.startswith("${{") and text.endswith("}}"):
        text = text[3:-2].strip()
    m = REPOSITORY_CONDITION.match(text)
    if not m or repository is None:
        return None
    same = m.group(2).lower() == repository.lower()
    return same if m.group(1) == "==" else not same


def job_of(workflow_text):
    return (yaml.safe_load(workflow_text).get("jobs") or {}).get(JOB)


def steps_of(workflow_text):
    """[(name, script, env, workdir) | (name, None, None, None) for a uses: step]."""
    job = job_of(workflow_text)
    if not job:
        return None
    job_env = {k: str(v) for k, v in (job.get("env") or {}).items()}
    found = []
    for i, step in enumerate(job.get("steps") or [], 1):
        name = step.get("name") or step.get("uses") or f"step {i}"
        if "run" in step:
            env = dict(job_env, **{k: str(v) for k, v in (step.get("env") or {}).items()})
            found.append((name, step["run"], env, step.get("working-directory")))
        else:
            found.append((name, None, None, None))
    return found


EXPRESSION = re.compile(r"\$\{\{\s*([^}]*?)\s*\}\}")


def resolve(text, tree):
    """The GitHub expressions a run step may carry. Only github.workspace has a meaning here --
    the exported tree --; any other one is returned as unresolved instead of guessed."""
    unresolved = []

    def sub(m):
        if m.group(1) == "github.workspace":
            return str(tree)
        unresolved.append(m.group(0))
        return m.group(0)

    return EXPRESSION.sub(sub, text or ""), unresolved


def main(argv):
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--rev", default="HEAD")
    ap.add_argument("--keep", action="store_true", help="leave the exported tree in place")
    args = ap.parse_args(argv)

    repo = ROOT
    sha = git(repo, "rev-parse", "--short", args.rev).stdout.strip()
    if not sha:
        print(f"{repo.name}: {args.rev} is not a revision")
        return 2
    shown = git(repo, "show", f"{args.rev}:{WORKFLOW}")
    if shown.returncode != 0:
        print(f"{repo.name}@{sha} has no {WORKFLOW}: no site to check")
        return 2
    steps = steps_of(shown.stdout)
    if steps is None:
        print(f"{repo.name}@{sha}: {WORKFLOW} has no '{JOB}' job")
        return 2
    condition = job_of(shown.stdout).get("if")
    if condition is not None:
        repository = origin_repository(repo)
        verdict = runs_here(str(condition), repository)
        if verdict is False:
            print(f"{repo.name}@{sha}: the '{JOB}' job does not run in {repository} "
                  f"(if: {condition}): there is no site to check")
            return 3
        if verdict is None:
            print(f"  ??   the '{JOB}' job's if: ({condition}) is not evaluated here: its steps run as if it held")
    runnable = [s for s in steps if s[1] is not None]
    for tool in ("bash", "python3") + (("quarto",) if any("quarto" in s[1] for s in runnable) else ()):
        if not shutil.which(tool):
            print(f"{tool} is not installed here, and the workflow needs it")
            return 2

    tmp = pathlib.Path(tempfile.mkdtemp(prefix=f"check-site-{repo.name}-"))
    tree = tmp / "tree"
    index_env = dict(os.environ, GIT_INDEX_FILE=str(tmp / "index"))
    for cmd in (("read-tree", args.rev), ("checkout-index", "-a", f"--prefix={tree}/")):
        done = git(repo, *cmd, env=index_env)
        if done.returncode != 0:
            print(f"could not write out {args.rev}: git {cmd[0]}: {done.stderr.strip()}")
            shutil.rmtree(tmp, ignore_errors=True)
            return 2

    print(f"{repo.name}@{sha}: the '{JOB}' job of {WORKFLOW}, {len(runnable)} run step(s), in {tree}")
    failed = None
    try:
        for name, script, env, workdir in steps:
            if script is None:
                print(f"  --   {name}  (uses: step, not run here)")
                continue
            script, left = resolve(script, tree)
            workdir, more = resolve(workdir, tree)
            env = {k: resolve(v, tree)[0] for k, v in env.items()}
            left += more + [x for v in env.values() for x in EXPRESSION.findall(v)]
            if left:
                print(f"  ??   {name}: carries {', '.join(left)}, which has no meaning outside CI")
                return 2
            started = time.monotonic()
            done = subprocess.run(["bash", "-e", "-c", script], cwd=tree / workdir,
                                  env=dict(os.environ, **env), capture_output=True, text=True)
            elapsed = int(time.monotonic() - started)
            print(f"  {'OK ' if done.returncode == 0 else 'RED'}  {name}  ({elapsed}s, rc={done.returncode})")
            if done.returncode != 0:
                for line in (done.stdout + done.stderr).strip().splitlines()[-15:]:
                    print(f"         {line}")
                failed = name
                break
    finally:
        if args.keep:
            print(f"tree kept in {tree}")
        else:
            shutil.rmtree(tmp, ignore_errors=True)
    if failed:
        print(f"site check RED at '{failed}': the deploy of {repo.name}@{sha} would not happen")
        return 1
    print(f"site check green: every run step of '{JOB}' passed on {repo.name}@{sha}")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
