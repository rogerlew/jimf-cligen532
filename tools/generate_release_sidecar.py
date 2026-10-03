#!/usr/bin/env python3
"""Generate a cryptographically bound provenance sidecar for a CLIGEN binary."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import platform
import re
import shutil
import subprocess
from datetime import datetime, timezone
from pathlib import Path


SCHEMA = "cligen-binary-provenance-v1"
SOURCE_NAMES = {"makefile"}
SOURCE_SUFFIXES = {".f", ".inc"}


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def run_text(args: list[str], cwd: Path | None = None) -> str:
    try:
        result = subprocess.run(
            args, cwd=cwd, check=False, capture_output=True, text=True
        )
    except OSError:
        return ""
    return result.stdout.strip() if result.returncode == 0 else ""


def git_text(source_root: Path, *args: str) -> str:
    return run_text(["git", *args], cwd=source_root)


def source_inputs(source_root: Path) -> list[Path]:
    source_dir = source_root / "cligen532"
    paths = [
        path
        for path in source_dir.iterdir()
        if path.is_file()
        and (path.suffix.lower() in SOURCE_SUFFIXES or path.name in SOURCE_NAMES)
    ]
    return sorted(paths, key=lambda path: path.relative_to(source_root).as_posix())


def file_manifest(paths: list[Path], source_root: Path) -> list[dict[str, object]]:
    return [
        {
            "path": path.relative_to(source_root).as_posix(),
            "sha256": sha256(path),
            "size_bytes": path.stat().st_size,
        }
        for path in paths
    ]


def manifest_sha256(manifest: list[dict[str, object]]) -> str:
    canonical = json.dumps(
        manifest, ensure_ascii=False, separators=(",", ":"), sort_keys=True
    ).encode("utf-8")
    return hashlib.sha256(canonical).hexdigest()


def scoped_git_status(source_root: Path, paths: list[Path]) -> list[str]:
    relative = [path.relative_to(source_root).as_posix() for path in paths]
    output = git_text(
        source_root, "status", "--porcelain=v1", "--untracked-files=all", "--", *relative
    )
    return output.splitlines() if output else []


def compiler_path(value: str) -> Path:
    resolved = shutil.which(value) if os.sep not in value else value
    if not resolved:
        raise FileNotFoundError(f"compiler not found: {value}")
    return Path(resolved).resolve()


def cligen_version(binary: Path) -> str:
    output = run_text([str(binary), "-h"])
    match = re.search(r"CLIGEN V-([0-9.]+)", output)
    return match.group(1) if match else "unknown"


def elf_metadata(binary: Path) -> dict[str, str]:
    notes = run_text(["readelf", "-n", str(binary)]) if shutil.which("readelf") else ""
    program_headers = (
        run_text(["readelf", "-l", str(binary)]) if shutil.which("readelf") else ""
    )
    build_id = ""
    interpreter = ""
    match = re.search(r"Build ID:\s*(\S+)", notes)
    if match:
        build_id = match.group(1)
    match = re.search(r"Requesting program interpreter:\s*([^\]]+)", program_headers)
    if match:
        interpreter = match.group(1)
    return {"build_id": build_id, "interpreter": interpreter}


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser()
    parser.add_argument("--binary", required=True, type=Path)
    parser.add_argument(
        "--binary-role", required=True, choices=("optimized", "backtrace")
    )
    parser.add_argument("--release-label", required=True)
    parser.add_argument(
        "--source-root", type=Path, default=Path(__file__).resolve().parents[1]
    )
    parser.add_argument("--source-repo", default=None)
    parser.add_argument("--compiler", default="gfortran")
    parser.add_argument("--compile-flag", action="append", default=[])
    parser.add_argument("--link-flag", action="append", default=[])
    parser.add_argument("--build-command", default="")
    parser.add_argument("--built-utc", default=None)
    parser.add_argument("--output", type=Path, default=None)
    parser.add_argument("--allow-dirty-sources", action="store_true")
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    binary = args.binary.resolve()
    source_root = args.source_root.resolve()
    if not binary.is_file():
        raise FileNotFoundError(binary)
    if not (source_root / ".git").exists():
        raise ValueError(f"source root is not a Git checkout: {source_root}")

    inputs = source_inputs(source_root)
    if not inputs:
        raise ValueError("no CLIGEN build inputs found")
    dirty = scoped_git_status(source_root, inputs)
    if dirty and not args.allow_dirty_sources:
        raise ValueError(
            "release source inputs are dirty; commit them first or pass "
            "--allow-dirty-sources to record an explicitly dirty build"
        )

    compiler = compiler_path(args.compiler)
    manifest = file_manifest(inputs, source_root)
    commit = git_text(source_root, "rev-parse", "HEAD")
    tree = git_text(source_root, "rev-parse", "HEAD^{tree}")
    if not commit or not tree:
        raise ValueError("unable to resolve source Git commit and tree")
    source_repo = args.source_repo or git_text(
        source_root, "config", "--get", "remote.origin.url"
    ) or "unknown"
    built_utc = args.built_utc or datetime.now(timezone.utc).strftime(
        "%Y-%m-%dT%H:%M:%SZ"
    )
    elf = elf_metadata(binary)

    compiler_version = run_text([str(compiler), "--version"])
    payload = {
        "schema": SCHEMA,
        "release_label": args.release_label,
        "binary": {
            "name": binary.name,
            "role": args.binary_role,
            "sha256": sha256(binary),
            "size_bytes": binary.stat().st_size,
            "format": (
                run_text(["file", "-b", str(binary)])
                if shutil.which("file")
                else "unknown"
            ),
            "cligen_version": cligen_version(binary),
            "elf_build_id": elf["build_id"],
            "elf_interpreter": elf["interpreter"],
        },
        "source": {
            "repository": source_repo,
            "commit": commit,
            "git_tree": tree,
            "dirty": bool(dirty),
            "dirty_entries": dirty,
            "manifest_sha256": manifest_sha256(manifest),
            "files": manifest,
        },
        "build": {
            "built_utc": built_utc,
            "command": args.build_command,
            "compiler_path": str(compiler),
            "compiler_sha256": sha256(compiler),
            "compiler_version": (
                compiler_version.splitlines()[0] if compiler_version else "unknown"
            ),
            "compile_flags": args.compile_flag,
            "link_flags": args.link_flag,
            "platform": platform.platform(),
            "machine": platform.machine(),
        },
    }
    output = args.output or Path(f"{binary}.json")
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(output)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
