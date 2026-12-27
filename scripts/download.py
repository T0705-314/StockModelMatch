"""Download daily bars from Tushare Pro into an ignored, local-only cache."""
from __future__ import annotations

import argparse
import csv
import datetime as dt
from getpass import getpass
import hashlib
import json
import math
import os
from pathlib import Path
import re
import sys
import time
import urllib.error
import urllib.request

ROOT = Path(__file__).resolve().parents[1]
RAW = ROOT / "data" / "raw"
FIELDS = "ts_code trade_date open high low close pre_close change pct_chg vol amount".split()
START = "20230702"
STOP = "20260114"
INDEX_STOP = "20260402"  # Original index scripts fetch more than the study window.
ENDPOINT = "https://api.tushare.pro"


class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        return None


def validate(rows, symbol, end):
    if len(rows) < 100:
        raise ValueError("Insufficient rows")
    days = []
    for row in rows:
        if set(row) != set(FIELDS) or row["ts_code"] != symbol:
            raise ValueError("Unexpected symbol or columns")
        day = row["trade_date"]
        if not re.fullmatch(r"\d{8}", day) or not START <= day <= end:
            raise ValueError("Date outside requested interval")
        dt.datetime.strptime(day, "%Y%m%d")
        days.append(day)
        if not all(math.isfinite(float(row[key])) for key in FIELDS[2:]):
            raise ValueError("Invalid quote")
        op, hi, lo, cl, prev = (float(row[k]) for k in FIELDS[2:7])
        if not (0 < lo <= min(op, cl) <= max(op, cl) <= hi and prev > 0):
            raise ValueError("Inconsistent OHLC")
        if min(float(row[k]) for k in ("vol", "amount")) < 0:
            raise ValueError("Negative volume or amount")
    if len(days) != len(set(days)):
        raise ValueError("Duplicate trading date")
    if days != sorted(days):
        raise ValueError("Unsorted quotes")


def fetch(symbol, is_index, end, token):
    query = {
        "api_name": "index_daily" if is_index else "daily",
        "token": token,
        "params": {"ts_code": symbol, "start_date": START, "end_date": end},
        "fields": ",".join(FIELDS),
    }
    req = urllib.request.Request(
        ENDPOINT, data=json.dumps(query).encode(), headers={"Content-Type": "application/json"}
    )
    opener = urllib.request.build_opener(NoRedirect)
    for attempt in range(4):
        try:
            with opener.open(req, timeout=30) as response:
                body = json.load(response)
            status = body.get("code")
            if str(status) != "0":
                # Keep server messages private, including possible credential echoes.
                if str(status) == "40203" and "分钟" in str(body.get("msg")) and attempt < 3:
                    print(f"{symbol}: minute quota reached. Retrying in 65 s.", flush=True)
                    time.sleep(65)
                    continue
                raise RuntimeError("Tushare denied request (check token, permissions and quota)")
            data = body["data"]
            if set(data["fields"]) != set(FIELDS):
                raise ValueError("Unexpected response fields")
            rows = [dict(zip(data["fields"], row, strict=True)) for row in data["items"]]
            rows.sort(key=lambda r: r["trade_date"])
            validate(rows, symbol, end)
            return rows
        except (urllib.error.URLError, TimeoutError, json.JSONDecodeError, ConnectionError):
            if attempt == 3:
                raise RuntimeError("Network or response error after four attempts") from None
            time.sleep(2 ** (attempt + 1))


def write_csv(path, columns, rows):
    temp = path.with_suffix(".part")
    with temp.open("w", newline="", encoding="utf-8") as fp:
        writer = csv.DictWriter(fp, fieldnames=columns, lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    temp.replace(path)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--refresh", action="store_true", help="replace existing cache after validation")
    parser.add_argument("--stocks-only", action="store_true", help="skip the index if permission is limited")
    parser.add_argument("--prompt", action="store_true", help="read a token interactively if required")
    args = parser.parse_args()
    token = os.environ.get("TUSHARE_TOKEN", "").strip()
    with (ROOT / "config/universe.csv").open(encoding="utf-8") as fp:
        universe = sorted(csv.DictReader(fp), key=lambda x: x["pool"] == "index")
    if args.stocks_only:
        universe = [row for row in universe if row["pool"] != "index"]
    RAW.mkdir(parents=True, exist_ok=True)
    inventory = []
    for i, spec in enumerate(universe, 1):
        symbol = spec["ts_code"]
        if not re.fullmatch(r"\d{6}\.(SZ|SH)", symbol):
            raise ValueError("Invalid exchange symbol")
        is_index = spec["pool"] == "index"
        end = INDEX_STOP if is_index else STOP
        path = RAW / f"{symbol}.csv"
        if path.exists() and not args.refresh:
            with path.open(encoding="utf-8") as fp:
                rows = list(csv.DictReader(fp))
            validate(rows, symbol, end)
            action = "cached"
        else:
            if not token and args.prompt:
                if not sys.stdin.isatty():
                    sys.exit("A local interactive terminal is required for --prompt.")
                token = getpass("Tushare token (hidden): ").strip()
            if not token:
                sys.exit("Set TUSHARE_TOKEN in your environment first. No credentials belong in files.")
            rows = fetch(symbol, is_index, end, token)
            write_csv(path, FIELDS, rows)
            action = "saved"
            time.sleep(1.3)
        study = [r for r in rows if r["trade_date"] <= STOP]
        inventory.append({
            **spec, "first": rows[0]["trade_date"], "last": rows[-1]["trade_date"],
            "rows": len(rows), "study_rows": len(study),
            "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        })
        print(f"{i:02}/{len(universe)} {symbol}: {len(rows)} {action}", flush=True)
    manifest = "manifest_stocks.csv" if args.stocks_only else "manifest.csv"
    write_csv(RAW.parent / manifest, list(inventory[0]), inventory)
    print(f"Verified {len(inventory)} series, {sum(x['rows'] for x in inventory)} rows.")


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, TypeError, RuntimeError, OSError) as error:
        # Avoid logging request objects, untrusted API text or paths.
        hint = str(error) if type(error) is RuntimeError else type(error).__name__
        sys.exit(f"Download stopped: {hint}. Check cache and retry.")
