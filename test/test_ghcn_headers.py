"""Check the GHCN export's fixed-width labels, including digit overflow."""

import sqlite3
import unittest
from contextlib import closing
from pathlib import Path


DB = Path(__file__).resolve().parents[1] / "db"
ROOT = DB / "GHCN_Intl_Stations"


class GhcnHeaders(unittest.TestCase):
    def test_station_headers(self):
        uri = (DB / "ghcn_stations.db").as_uri() + "?mode=ro"
        with closing(sqlite3.connect(uri, uri=True)) as catalog:
            rows = catalog.execute("SELECT par, desc FROM stations").fetchall()
        self.assertEqual(len(rows), 12704)
        for name, description in rows:
            with self.subTest(station=name):
                with (ROOT / "all_years" / name).open("rb") as station:
                    header = station.readline().rstrip(b"\r\n")
                # GHCN leaves all three numeric fields blank. A final digit
                # such as the 4 in ASN00026058 otherwise parses as a code.
                self.assertEqual(header[41:49], b" " * 8)
                # The original catalog builder removes literal quotes.
                self.assertEqual(header[:41].decode("ascii").strip().replace('"', ''), description)

    def test_tier_copies(self):
        for path in ROOT.glob("*-year/*.par"):
            with self.subTest(path=path):
                self.assertEqual(path.read_bytes(), (ROOT / "all_years" / path.name).read_bytes())
