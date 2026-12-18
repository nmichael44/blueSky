#!/usr/bin/env python3
"""Appends a main-branch BlueSky benchmark JSON result into bench-history.json."""

from __future__ import annotations

import argparse
import json
import sys
from datetime import datetime, timezone
from pathlib import Path

MAX_HISTORY_ENTRIES = 500


def main() -> int:
    parser = argparse.ArgumentParser(description="Append a benchmark run to bench-history.json.")
    parser.add_argument("--bench", required=True, type=Path, help="Benchmark JSON file from SimulationBenchmark --json")
    parser.add_argument("--history", required=True, type=Path, help="Path to bench-history.json")
    parser.add_argument("--sha", required=True, type=str, help="Full git commit SHA")
    parser.add_argument("--message", default="", type=str, help="Commit subject line")
    parser.add_argument("--date", default="", type=str, help="ISO-8601 UTC timestamp (defaults to now)")
    args = parser.parse_args()

    bench = json.loads(args.bench.read_text(encoding="utf-8"))

    history: list[dict] = []
    if args.history.exists() and args.history.stat().st_size > 0:
        loaded = json.loads(args.history.read_text(encoding="utf-8"))
        if isinstance(loaded, list):
            history = loaded

    timestamp = args.date.strip() or datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    subject = args.message.strip().splitlines()[0] if args.message.strip() else ""

    entry = {
        "sha": args.sha,
        "shortSha": args.sha[:7],
        "date": timestamp,
        "message": subject,
        "cores": bench["cores"],
        "mapWidth": bench["mapWidth"],
        "mapHeight": bench["mapHeight"],
        "initialEntities": bench["initialEntities"],
        "survivingEntities": bench["survivingEntities"],
        "measuredTicks": bench["measuredTicks"],
        "bitIdentical": bench["bitIdentical"],
        "stateHash": bench["stateHash"],
        "sequential": bench["sequential"],
        "parallel": bench["parallel"],
        "phasesMs": bench["phasesMs"],
    }

    # Replace in-place if the same commit SHA is re-benchmarked, otherwise append.
    existing_idx = next((i for i, item in enumerate(history) if item.get("sha") == args.sha), None)
    if existing_idx is not None:
        history[existing_idx] = entry
    else:
        history.append(entry)

    if len(history) > MAX_HISTORY_ENTRIES:
        history = history[-MAX_HISTORY_ENTRIES:]

    args.history.parent.mkdir(parents=True, exist_ok=True)
    args.history.write_text(json.dumps(history, indent=2) + "\n", encoding="utf-8")
    print(f"Updated {args.history} ({len(history)} total entries; latest={entry['shortSha']})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
