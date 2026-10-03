#!/usr/bin/env python3
"""Validate a CLIGEN binary provenance sidecar and its bound artifacts."""

from __future__ import annotations

import argparse
import hashlib
import json
import shutil
import subprocess
from pathlib import Path


SCHEMA = "cligen-binary-provenance-v1"


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def manifest_sha256(manifest: list[dict[str, object]]) -> str:
    canonical = json.dumps(
        manifest, ensure_ascii=False, separators=(",", ":"), sort_keys=True
    ).encode("utf-8")
    return hashlib.sha256(canonical).hexdigest()


def require(condition: bool, message: str) -> None:
    if not condition:
        raise ValueError(message)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser()
    parser.add_argument("--sidecar", required=True, type=Path)
    parser.add_argument(
        "--binary",
        type=Path,
        help="Binary to verify. Defaults to the sidecar path without its .json suffix.",
    )
    parser.add_argument("--source-root", type=Path)
    parser.add_argument("--compiler", help="Compiler executable to hash and verify.")
    parser.add_argument("--expect-elf-interpreter")
    parser.add_argument("--expect-release-label")
    parser.add_argument(
        "--expect-binary-role", choices=("optimized", "backtrace")
    )
    parser.add_argument("--require-clean-source", action="store_true")
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    sidecar = args.sidecar.resolve()
    payload = json.loads(sidecar.read_text(encoding="utf-8"))
    require(payload.get("schema") == SCHEMA, f"schema must be {SCHEMA}")

    binary_data = payload.get("binary")
    source_data = payload.get("source")
    build_data = payload.get("build")
    require(isinstance(binary_data, dict), "binary section is required")
    require(isinstance(source_data, dict), "source section is required")
    require(isinstance(build_data, dict), "build section is required")
    assert isinstance(binary_data, dict)
    assert isinstance(source_data, dict)
    assert isinstance(build_data, dict)

    binary = (args.binary or sidecar.with_suffix("")).resolve()
    require(binary.is_file(), f"binary not found: {binary}")
    require(binary_data.get("name") == binary.name, "binary name mismatch")
    require(binary_data.get("sha256") == sha256(binary), "binary SHA-256 mismatch")
    require(binary_data.get("size_bytes") == binary.stat().st_size, "binary size mismatch")

    if args.expect_release_label:
        require(payload.get("release_label") == args.expect_release_label, "release label mismatch")
    if args.expect_binary_role:
        require(binary_data.get("role") == args.expect_binary_role, "binary role mismatch")
    if args.expect_elf_interpreter:
        require(
            binary_data.get("elf_interpreter") == args.expect_elf_interpreter,
            "ELF interpreter mismatch",
        )
    if args.require_clean_source:
        require(source_data.get("dirty") is False, "sidecar records dirty source inputs")

    files = source_data.get("files")
    require(isinstance(files, list) and files, "source files manifest is required")
    assert isinstance(files, list)
    require(
        source_data.get("manifest_sha256") == manifest_sha256(files),
        "source manifest SHA-256 mismatch",
    )

    required_build_fields = (
        "built_utc",
        "command",
        "compiler_path",
        "compiler_sha256",
        "compiler_version",
        "compile_flags",
        "link_flags",
        "platform",
        "machine",
    )
    for field in required_build_fields:
        require(field in build_data, f"build.{field} is required")

    if args.compiler:
        resolved = shutil.which(args.compiler) if "/" not in args.compiler else args.compiler
        require(bool(resolved), f"compiler not found: {args.compiler}")
        compiler = Path(str(resolved)).resolve()
        require(
            build_data.get("compiler_sha256") == sha256(compiler),
            "compiler SHA-256 mismatch",
        )

    if args.source_root:
        source_root = args.source_root.resolve()
        head = subprocess.run(
            ["git", "rev-parse", "HEAD"],
            cwd=source_root,
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()
        tree = subprocess.run(
            ["git", "rev-parse", "HEAD^{tree}"],
            cwd=source_root,
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()
        require(source_data.get("commit") == head, "source Git commit mismatch")
        require(source_data.get("git_tree") == tree, "source Git tree mismatch")
        relative_paths = []
        for entry in files:
            require(isinstance(entry, dict), "invalid source manifest entry")
            assert isinstance(entry, dict)
            relative = Path(str(entry.get("path", "")))
            require(
                not relative.is_absolute() and ".." not in relative.parts,
                f"invalid source path: {relative}",
            )
            relative_paths.append(relative.as_posix())
            path = source_root / relative
            require(path.is_file(), f"source input not found: {path}")
            require(entry.get("sha256") == sha256(path), f"source SHA-256 mismatch: {path}")
            require(entry.get("size_bytes") == path.stat().st_size, f"source size mismatch: {path}")
        if args.require_clean_source:
            status = subprocess.run(
                [
                    "git",
                    "status",
                    "--porcelain=v1",
                    "--untracked-files=all",
                    "--",
                    *relative_paths,
                ],
                cwd=source_root,
                check=True,
                capture_output=True,
                text=True,
            ).stdout.strip()
            require(not status, "current source inputs are dirty")

    print(f"sidecar_ok={sidecar}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
