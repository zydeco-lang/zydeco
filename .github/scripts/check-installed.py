"""Verify installed frontends after moving their build checkout away."""

import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tarfile
import tempfile


REPO = Path(__file__).resolve().parents[2]


def build(source, prefix, target):
    # Share one dev build across installs and tests, without release LTO or
    # the workspace's extra optimization for third-party dev dependencies.
    cargo = ["cargo", "--config", 'profile.dev.package."*".opt-level=0']
    options = ["--locked", "--target-dir", target, "--profile", "dev"]
    env = dict(os.environ, CARGO_PROFILE_DEV_DEBUG="0", CARGO_PROFILE_DEV_INCREMENTAL="false")
    for package in ("cli", "tui"):
        subprocess.run(
            [*cargo, "install", *options, "--root", prefix, "--path", package],
            cwd=source, env=env, check=True,
        )

    # Get exact paths from Cargo, independent of target layout and filename hashes.
    messages = subprocess.check_output(
        [
            *cargo, "test", *options, "--no-run", "--message-format=json-render-diagnostics",
            "-p", "zydeco-tui", "-p", "zydeco-session", "-p", "zydeco-cli", "--lib", "--test", "package",
        ],
        cwd=source, env=env, text=True,
    )
    return {
        event["target"]["name"]: Path(event["executable"])
        for event in map(json.loads, messages.splitlines())
        if event["reason"] == "compiler-artifact" and event["profile"]["test"] and event["executable"]
    }


def run_tests(harness, directory, *filters):
    print("Running", harness.name, *filters, flush=True)
    result = subprocess.run([harness, *filters], cwd=directory, stdout=subprocess.PIPE, text=True)
    print(result.stdout, flush=True)
    result.check_returncode()
    if "running 0 tests" in result.stdout:
        raise RuntimeError(f"no matching tests for {harness.name}")
    for pattern in filters:
        if pattern not in result.stdout:
            raise RuntimeError(f"no {harness.name} tests matched {pattern!r}")


def check_install(tmp):
    source = tmp / "source"
    prefix = tmp / "install"
    archive = tmp / "source.tar"
    # A commit timestamp can make Cargo reuse generated includes from an older
    # temporary checkout. Refresh local sources while keeping dependency builds.
    subprocess.run(["git", "archive", "--mtime=now", "-o", archive, "HEAD"], cwd=REPO, check=True)
    with tarfile.open(archive) as files:
        files.extractall(source, filter="data")

    target = Path(os.environ.get("CARGO_TARGET_DIR", tmp / "target")).resolve()
    tests = build(source, prefix, target)
    cli = prefix / "bin" / "zydeco"
    tui = prefix / "bin" / "zydeco-tui"

    # Keep the quick start free of project declarations. Only the named package
    # test needs the workspace discovery rules. Neither directory gets lib/std.
    standalone = tmp / "standalone"
    standalone.mkdir()
    readme = (source / "README.md").read_text(encoding="utf-8")
    quick_start = readme.partition("## Quick Start\n")[2].partition("\n## ")[0]
    example = re.search(r"```zydeco\n(.*?)```", quick_start, re.DOTALL)
    if not example:
        raise RuntimeError("missing Zydeco quick start example in README.md")
    (standalone / "hello-world.zy").write_text(example[1], encoding="utf-8")
    project = tmp / "project"
    for name in ("workspace.zy", "lib/tests/std/bool.zy", "lib/tests/builtin/exit.zy"):
        (project / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source / name, project / name)

    source.rename(tmp / "moved")
    print("Checking the installed CLI without its build checkout", flush=True)
    subprocess.run([cli, "check", "hello-world.zy"], cwd=standalone, check=True)
    for target in ("interpreter", "exe"):
        output = subprocess.check_output([cli, "run", "-t", target, "hello-world.zy"], cwd=standalone)
        if output != b"hello, world!\n":
            raise RuntimeError(f"unexpected quick start output from {target}: {output!r}")
    status = subprocess.run([cli, "run", "lib/tests/builtin/exit.zy"], cwd=project).returncode
    if status != 3:
        raise RuntimeError(f"expected exit.zy to exit with 3, got {status}")
    subprocess.run([cli, "check", "-p", "/std"], cwd=project, check=True)
    result = subprocess.run(
        [cli, "test", "lib/tests/std/bool.zy"], cwd=project, stdout=subprocess.PIPE, text=True,
    )
    print(result.stdout, flush=True)
    result.check_returncode()
    if "1 passed; 0 failed." not in result.stdout.splitlines():
        raise RuntimeError("expected one passing std test")

    # Run the same test executables after the move. Only the TUI suite is
    # self-contained in full. Other suites also have checkout-dependent cases.
    if not tui.is_file() or not os.access(tui, os.X_OK):
        raise RuntimeError("missing installed zydeco-tui executable")
    run_tests(tests["zydeco_tui"], standalone)
    run_tests(
        tests["zydeco_session"], standalone,
        "source::prelude::tests::", "coverage_facts_are_demand_driven_per_analysis",
    )
    run_tests(
        tests["package"], standalone,
        "installed_", "bundled_discovery_", "local_sources_take_precedence_",
    )
    if any((path / "lib/std").exists() for path in (standalone, project)):
        raise RuntimeError("the compiler wrote the standard library into the project")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="zydeco-install-", dir=os.getenv("RUNNER_TEMP")) as directory:
        tmp = Path(directory).resolve()
        if tmp.is_relative_to(REPO):
            raise RuntimeError("use a temporary directory outside the checkout")
        check_install(tmp)
