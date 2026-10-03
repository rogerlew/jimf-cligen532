#!/usr/bin/env python3
"""Contract tests for CLIGEN release provenance sidecars."""

from __future__ import annotations

import hashlib
import json
import os
import subprocess
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
GENERATOR = ROOT / "tools" / "generate_release_sidecar.py"
VALIDATOR = ROOT / "tools" / "validate_release_sidecar.py"


def initialize_fixture(tmp_path: Path) -> tuple[Path, Path, Path]:
    repo = tmp_path / "repo"
    source = repo / "cligen532"
    source.mkdir(parents=True)
    (source / "cligen.f").write_text("      program cligen\n      end\n")
    (source / "cbk1.inc").write_text("c fixture include\n")
    (source / "makefile").write_text("all:\n\t@true\n")
    subprocess.run(["git", "init", "-q"], cwd=repo, check=True)
    subprocess.run(["git", "config", "user.email", "fixture@example.invalid"], cwd=repo, check=True)
    subprocess.run(["git", "config", "user.name", "Fixture"], cwd=repo, check=True)
    subprocess.run(["git", "add", "cligen532"], cwd=repo, check=True)
    subprocess.run(["git", "commit", "-qm", "fixture"], cwd=repo, check=True)

    binary = tmp_path / "cligen532"
    binary.write_bytes(b"fixture-binary\n")
    compiler = tmp_path / "fixture-gfortran"
    compiler.write_text("#!/bin/sh\necho 'fixture compiler 1.0'\n")
    compiler.chmod(0o755)
    return repo, binary, compiler


def generate(repo: Path, binary: Path, compiler: Path) -> Path:
    result = subprocess.run(
        [
            sys.executable,
            str(GENERATOR),
            "--binary",
            str(binary),
            "--binary-role",
            "optimized",
            "--release-label",
            "fixture-release",
            "--source-root",
            str(repo),
            "--compiler",
            str(compiler),
            "--compile-flag=-O3",
            "--link-flag=-static-libgfortran",
            "--build-command",
            "fixture build",
            "--built-utc",
            "2026-10-03T00:00:00Z",
        ],
        text=True,
        capture_output=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    return Path(f"{binary}.json")


def validate(
    sidecar: Path, binary: Path, repo: Path, compiler: Path
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [
            sys.executable,
            str(VALIDATOR),
            "--sidecar",
            str(sidecar),
            "--binary",
            str(binary),
            "--source-root",
            str(repo),
            "--compiler",
            str(compiler),
            "--expect-release-label",
            "fixture-release",
            "--expect-binary-role",
            "optimized",
            "--require-clean-source",
        ],
        text=True,
        capture_output=True,
        check=False,
    )


def test_sidecar_binds_binary_sources_commit_and_compiler(tmp_path: Path) -> None:
    repo, binary, compiler = initialize_fixture(tmp_path)
    sidecar = generate(repo, binary, compiler)
    payload = json.loads(sidecar.read_text())

    assert payload["schema"] == "cligen-binary-provenance-v1"
    assert payload["binary"]["sha256"] == hashlib.sha256(binary.read_bytes()).hexdigest()
    assert payload["source"]["dirty"] is False
    assert len(payload["source"]["commit"]) == 40
    assert len(payload["source"]["git_tree"]) == 40
    assert len(payload["source"]["manifest_sha256"]) == 64
    assert payload["build"]["compiler_sha256"] == hashlib.sha256(compiler.read_bytes()).hexdigest()
    assert payload["build"]["compile_flags"] == ["-O3"]
    assert validate(sidecar, binary, repo, compiler).returncode == 0

    compiler.write_text("#!/bin/sh\necho 'tampered compiler'\n")
    result = validate(sidecar, binary, repo, compiler)
    assert result.returncode != 0
    assert "compiler SHA-256 mismatch" in result.stderr


def test_validator_rejects_binary_and_source_tampering(tmp_path: Path) -> None:
    repo, binary, compiler = initialize_fixture(tmp_path)
    sidecar = generate(repo, binary, compiler)

    binary.write_bytes(b"tampered binary\n")
    result = validate(sidecar, binary, repo, compiler)
    assert result.returncode != 0
    assert "binary SHA-256 mismatch" in result.stderr

    binary.write_bytes(b"fixture-binary\n")
    (repo / "cligen532" / "cligen.f").write_text("c tampered source\n")
    result = validate(sidecar, binary, repo, compiler)
    assert result.returncode != 0
    assert "source SHA-256 mismatch" in result.stderr


def test_generator_rejects_dirty_build_inputs(tmp_path: Path) -> None:
    repo, binary, compiler = initialize_fixture(tmp_path)
    (repo / "cligen532" / "cligen.f").write_text("c dirty source\n")
    result = subprocess.run(
        [
            sys.executable,
            str(GENERATOR),
            "--binary",
            str(binary),
            "--binary-role",
            "optimized",
            "--release-label",
            "fixture-release",
            "--source-root",
            str(repo),
            "--compiler",
            str(compiler),
        ],
        text=True,
        capture_output=True,
        check=False,
        env={**os.environ, "LC_ALL": "C"},
    )
    assert result.returncode != 0
    assert "release source inputs are dirty" in result.stderr
