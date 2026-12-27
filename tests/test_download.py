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

    def test_csi_units_and_prior_close(self):
        records = []
        for i, row in enumerate(synthetic()):
            records.append(dict(tradeDate=row["trade_date"], indexCode="399808", open=110,
                                high=112, low=109, close=110 + i % 2, change=1, changePct=.91,
                                tradingVol=122500, tradingValue=1.25))
        records.insert(0, dict(records[0], tradeDate="20230630", close=107))
        bars = dl.normalize_csi(records[::-1])
        self.assertEqual(bars[0]["pre_close"], 107)
        self.assertEqual(bars[1]["pre_close"], 110)
        self.assertEqual(bars[0]["vol"], 1225)
        self.assertEqual(bars[0]["amount"], 125000)
        with self.assertRaises(ValueError):
            dl.normalize_csi(records[1:])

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
