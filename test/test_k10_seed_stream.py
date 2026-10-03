#!/usr/bin/env python3
"""Regression coverage for the positive ``-rN`` k10 stream contract."""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from datetime import date, timedelta
from pathlib import Path

from cli_field_compare import FIELDS, compare


ROOT = Path(__file__).resolve().parents[1]
SOURCE_DIR = ROOT / "cligen532"
STATION = ROOT / "db" / "2015_par_files" / "or354811.par"
CONTRACT_BLOCK = (
    "c -------- Advance all ten active RNG streams as one -rN realization.\n"
    "                fx=randn(k10)\n"
)


def write_all_wet_observed(path: Path) -> None:
    current = date(1980, 1, 1)
    stop = date(1981, 1, 1)
    rows = []
    while current < stop:
        rows.append(
            f"{current.month:5d}{current.day:5d}{current.year:5d}"
            f"{10 + current.day:5d}{60 + current.month:5d}{40 + current.month:5d}"
        )
        current += timedelta(days=1)
    path.write_text("\n".join(rows) + "\n")


def build(source_dir: Path) -> Path:
    subprocess.run(
        ["make", "clean"], cwd=source_dir, check=True, capture_output=True, text=True
    )
    subprocess.run(
        ["make", "cligen532"],
        cwd=source_dir,
        check=True,
        capture_output=True,
        text=True,
    )
    return source_dir / "cligen532"


def run_observed(binary: Path, work_dir: Path, seed: str | None) -> bytes:
    output = work_dir / "output.cli"
    command = [
        str(binary),
        "-istation.par",
        "-ooutput.cli",
        "-Oobserved.prn",
        "-t6",
        "-I2",
        "-F",
    ]
    if seed is not None:
        command.append(f"-r{seed}")
    subprocess.run(command, cwd=work_dir, check=True, capture_output=True)
    return output.read_bytes()


class K10SeedStreamContractTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("gfortran") is None:
            raise unittest.SkipTest("gfortran is required")
        if not STATION.exists():
            raise unittest.SkipTest(f"station fixture is unavailable: {STATION}")
        cls.temp = tempfile.TemporaryDirectory(prefix="cligen-k10-test-")
        cls.work = Path(cls.temp.name)
        cls.current_source = cls.work / "current"
        cls.legacy_source = cls.work / "legacy"
        shutil.copytree(SOURCE_DIR, cls.current_source)
        shutil.copytree(SOURCE_DIR, cls.legacy_source)

        legacy_fortran = cls.legacy_source / "cligen.f"
        text = legacy_fortran.read_text()
        if text.count(CONTRACT_BLOCK) != 1:
            raise AssertionError("expected exactly one positive -rN k10 contract block")
        legacy_fortran.write_text(text.replace(CONTRACT_BLOCK, "", 1))

        cls.current_binary = build(cls.current_source)
        cls.legacy_binary = build(cls.legacy_source)
        shutil.copy(STATION, cls.work / "station.par")
        write_all_wet_observed(cls.work / "observed.prn")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.temp.cleanup()

    def capture(self, binary: Path, seed: str | None, label: str) -> tuple[bytes, Path]:
        payload = run_observed(binary, self.work, seed)
        retained = self.work / f"{label}.cli"
        retained.write_bytes(payload)
        return payload, retained

    def test_default_and_r0_are_byte_compatible(self) -> None:
        for seed, label in ((None, "default"), ("0", "r0")):
            with self.subTest(seed=label):
                legacy, _ = self.capture(self.legacy_binary, seed, f"legacy-{label}")
                current, _ = self.capture(self.current_binary, seed, f"current-{label}")
                self.assertEqual(legacy, current)

    def test_positive_advances_change_only_observed_time_to_peak(self) -> None:
        current_paths = {}
        for seed in ("1", "2"):
            with self.subTest(seed=seed):
                _, legacy_path = self.capture(
                    self.legacy_binary, seed, f"legacy-r{seed}"
                )
                current, current_path = self.capture(
                    self.current_binary, seed, f"current-r{seed}"
                )
                repeated, _ = self.capture(
                    self.current_binary, seed, f"current-r{seed}-repeat"
                )
                self.assertEqual(current, repeated)
                changes = compare(legacy_path, current_path)[
                    "changed_records_by_field"
                ]
                self.assertGreater(changes["time_to_peak"], 0)
                self.assertEqual(
                    {field: count for field, count in changes.items() if count},
                    {"time_to_peak": changes["time_to_peak"]},
                )
                current_paths[seed] = current_path

        between_seeds = compare(current_paths["1"], current_paths["2"])[
            "changed_records_by_field"
        ]
        self.assertGreater(between_seeds["time_to_peak"], 0)
        self.assertEqual(set(between_seeds), set(FIELDS))


if __name__ == "__main__":
    unittest.main()
