#!/usr/bin/env python3
"""Compare CLIGEN daily records by semantic field.

The command prints JSON containing whole-file hashes, per-field hashes, and
per-field difference counts. Header text is intentionally excluded from the
field hashes so command-line provenance does not masquerade as climate data.
"""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path


FIELDS = (
    "precipitation",
    "duration",
    "time_to_peak",
    "peak_to_average_intensity",
    "maximum_temperature",
    "minimum_temperature",
    "solar_radiation",
    "wind_velocity",
    "wind_direction",
    "dew_point",
)


def file_hash(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def parse_daily_records(path: Path) -> dict[tuple[int, int, int], tuple[str, ...]]:
    records: dict[tuple[int, int, int], tuple[str, ...]] = {}
    for line_number, line in enumerate(path.read_text().splitlines(), 1):
        parts = line.split()
        if len(parts) != 13:
            continue
        try:
            day, month, year = map(int, parts[:3])
            tuple(map(float, parts[3:]))
        except ValueError:
            continue
        key = (year, month, day)
        if key in records:
            raise ValueError(f"{path}:{line_number}: duplicate daily record {key}")
        records[key] = tuple(parts[3:])
    if not records:
        raise ValueError(f"{path}: no daily records found")
    return records


def field_hashes(records: dict[tuple[int, int, int], tuple[str, ...]]) -> dict[str, str]:
    hashes: dict[str, str] = {}
    dates = sorted(records)
    for index, field in enumerate(FIELDS):
        payload = "\n".join(
            f"{year:04d}-{month:02d}-{day:02d}\t{records[(year, month, day)][index]}"
            for year, month, day in dates
        )
        hashes[field] = hashlib.sha256(payload.encode()).hexdigest()
    return hashes


def describe(path: Path) -> dict[str, object]:
    records = parse_daily_records(path)
    return {
        "path": str(path),
        "sha256": file_hash(path),
        "record_count": len(records),
        "field_sha256": field_hashes(records),
    }


def compare(left_path: Path, right_path: Path) -> dict[str, object]:
    left = parse_daily_records(left_path)
    right = parse_daily_records(right_path)
    dates = sorted(set(left) | set(right))
    changed = {}
    for index, field in enumerate(FIELDS):
        changed[field] = sum(
            date not in left
            or date not in right
            or left[date][index] != right[date][index]
            for date in dates
        )
    return {
        "left": describe(left_path),
        "right": describe(right_path),
        "date_count": len(dates),
        "left_only_dates": len(set(left) - set(right)),
        "right_only_dates": len(set(right) - set(left)),
        "changed_records_by_field": changed,
    }


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("left", type=Path)
    parser.add_argument("right", nargs="?", type=Path)
    args = parser.parse_args()
    result = describe(args.left) if args.right is None else compare(args.left, args.right)
    print(json.dumps(result, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
