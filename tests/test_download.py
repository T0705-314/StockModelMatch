"""Offline contract checks; all quotes in this file are synthetic."""
import datetime as dt
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
import download as dl


def synthetic():
    start = dt.date(2024, 1, 1)
    rows = []
    for i in range(110):
        stamp = (start + dt.timedelta(i)).strftime("%Y%m%d")
        rows.append(dict(zip(dl.FIELDS, ["000009.SZ", stamp, 110, 111, 109, 110, 110, 0, 0, 10, 1100])))
    return rows


class DownloadContracts(unittest.TestCase):
    def test_valid_and_invalid(self):
        dl.validate(synthetic(), "000009.SZ", dl.STOP)
        for key, value in [("ts_code", "000155.SZ"), ("high", 100), ("low", -1),
                           ("vol", -2), ("amount", "NaN"), ("trade_date", "20240231"),
                           ("trade_date", "20240101"), ("close", "Inf")]:
            with self.subTest(key=key, value=value), self.assertRaises(ValueError):
                rows = synthetic()
                rows[-1][key] = value
                dl.validate(rows, "000009.SZ", dl.STOP)

    def test_does_not_redirect(self):
        self.assertTrue(dl.ENDPOINT.startswith("https://"))
        self.assertIsNone(dl.NoRedirect().redirect_request())

    def test_cache_rechecked_offline(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            (base / "config").mkdir()
            raw = base / "data" / "raw"
            raw.mkdir(parents=True)
            (base / "config/universe.csv").write_text(
                "ts_code,name,pool\n000009.SZ,example,selection\n", encoding="utf-8")
            dl.write_csv(raw / "000009.SZ.csv", dl.FIELDS, synthetic())
            with patch.object(dl, "ROOT", base), patch.object(dl, "RAW", raw), \
                    patch.object(dl, "fetch", side_effect=AssertionError("unexpected network")), \
                    patch.object(sys, "argv", ["download.py"]), patch.dict(os.environ, {}, clear=True):
                dl.main()
                self.assertTrue((base / "data/manifest.csv").exists())
                (raw / "000009.SZ.csv").write_text("bad\n", encoding="utf-8")
                with self.assertRaises(ValueError):
                    dl.main()


if __name__ == "__main__":
    unittest.main()
