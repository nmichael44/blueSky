#!/usr/bin/env python3
"""Compares BlueSky SC2-scale benchmark JSON reports (base vs PR) and generates a Markdown summary."""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

MARKER = "<!-- bluesky-benchmark-report -->"
MIN_DENOM_MS = 0.5


def pct_delta(base: float, pr: float) -> float:
    if base <= 0.0:
        return 0.0
    return ((pr - base) / base) * 100.0


def fmt_delta(base: float, pr: float, warn_pct: float, fail_pct: float) -> str:
    if base < 0.005 and pr < 0.005:
        return "0.0%"
    if base <= 0.0:
        return "n/a"
    d = pct_delta(base, pr)
    sign = "+" if d > 0 else ""
    if base >= MIN_DENOM_MS and d > fail_pct:
        return f"**{sign}{d:.1f}%** :red_circle:"
    if base >= MIN_DENOM_MS and d > warn_pct:
        return f"**{sign}{d:.1f}%** :warning:"
    if d <= -5.0:
        return f"**{sign}{d:.1f}%** :green_circle:"
    return f"{sign}{d:.1f}%"


def build_report(
    pr: dict,
    base: dict | None,
    warn_pct: float,
    fail_pct: float,
    budget_ms: float,
) -> tuple[str, list[str], list[str]]:
    failures: list[str] = []
    warnings: list[str] = []

    if not pr.get("bitIdentical", False):
        failures.append("Determinism failure: `SequentialStepper` and `ParallelStepper` produced different `StateHash`!")

    par_avg = pr["parallel"]["avgMs"]
    seq_avg = pr["sequential"]["avgMs"]
    if par_avg > budget_ms:
        failures.append(f"`ParallelStepper` avg ({par_avg:.2f} ms/tick) exceeded {budget_ms:.0f} ms (20 Hz) tick budget.")

    if base is not None:
        base_seq = base["sequential"]["avgMs"]
        base_par = base["parallel"]["avgMs"]
        seq_d = pct_delta(base_seq, seq_avg)
        par_d = pct_delta(base_par, par_avg)
        if base_seq >= MIN_DENOM_MS and seq_d > fail_pct:
            failures.append(f"`SequentialStepper` regressed by +{seq_d:.1f}% (threshold: +{fail_pct:.0f}%).")
        elif base_seq >= MIN_DENOM_MS and seq_d > warn_pct:
            warnings.append(f"`SequentialStepper` slowed by +{seq_d:.1f}% (warning threshold: +{warn_pct:.0f}%).")

        if base_par >= MIN_DENOM_MS and par_d > fail_pct:
            failures.append(f"`ParallelStepper` regressed by +{par_d:.1f}% (threshold: +{fail_pct:.0f}%).")
        elif base_par >= MIN_DENOM_MS and par_d > warn_pct:
            warnings.append(f"`ParallelStepper` slowed by +{par_d:.1f}% (warning threshold: +{warn_pct:.0f}%).")

    if failures:
        status = ":x: **Performance Regression / Check Failed**"
    elif warnings:
        status = ":warning: **Passed with Performance Warning**"
    elif base is not None and (pct_delta(base["sequential"]["avgMs"], seq_avg) <= -5.0 or pct_delta(base["parallel"]["avgMs"], par_avg) <= -5.0):
        status = ":rocket: **Performance Improved**"
    else:
        status = ":white_check_mark: **Performance Check Passed**"

    w = pr["mapWidth"]
    h = pr["mapHeight"]
    lines: list[str] = [
        MARKER,
        f"### BlueSky SC2-Scale Benchmark (`{w}x{h}`, {pr['initialEntities']} entities, {pr['measuredTicks']} ticks, {pr['cores']} vCPU)",
        "",
        f"**Status:** {status}",
        "",
    ]

    for msg in failures:
        lines.append(f"- :x: {msg}")
    for msg in warnings:
        lines.append(f"- :warning: {msg}")
    if failures or warnings:
        lines.append("")

    if base is not None:
        lines.extend([
            "#### End-to-End (`50 ms` = 20 Hz budget)",
            "| Metric | `main` | PR | Delta |",
            "| :--- | ---: | ---: | ---: |",
            f"| Sequential avg | {base['sequential']['avgMs']:.2f} ms | {seq_avg:.2f} ms | {fmt_delta(base['sequential']['avgMs'], seq_avg, warn_pct, fail_pct)} |",
            f"| Sequential p95 | {base['sequential']['p95Ms']:.2f} ms | {pr['sequential']['p95Ms']:.2f} ms | {fmt_delta(base['sequential']['p95Ms'], pr['sequential']['p95Ms'], warn_pct, fail_pct)} |",
            f"| Parallel avg | {base['parallel']['avgMs']:.2f} ms | {par_avg:.2f} ms | {fmt_delta(base['parallel']['avgMs'], par_avg, warn_pct, fail_pct)} |",
            f"| Parallel p95 | {base['parallel']['p95Ms']:.2f} ms | {pr['parallel']['p95Ms']:.2f} ms | {fmt_delta(base['parallel']['p95Ms'], pr['parallel']['p95Ms'], warn_pct, fail_pct)} |",
            f"| Budget used (Parallel) | {(base['parallel']['avgMs'] / budget_ms) * 100:.1f}% | {(par_avg / budget_ms) * 100:.1f}% | — |",
            "",
            "#### Sequential Per-Phase Breakdown",
            "| Phase | `main` | PR | Delta |",
            "| :--- | ---: | ---: | ---: |",
        ])
        phase_rows = [
            ("FlowFields", "flowFields"),
            ("Movement", "movement"),
            ("Combat", "combat"),
            ("VisionGrid", "visionGrid"),
            ("Resolution", "resolution"),
            ("SpatialGrid", "spatialGrid"),
            ("Command", "command"),
            ("Economy", "economy"),
            ("**Total**", "total"),
        ]
        for label, key in phase_rows:
            b_val = base["phasesMs"][key]
            p_val = pr["phasesMs"][key]
            lines.append(
                f"| {label} | {b_val:.3f} ms | {p_val:.3f} ms | {fmt_delta(b_val, p_val, warn_pct, fail_pct)} |"
            )

        hash_match = "matches `main`" if base["stateHash"] == pr["stateHash"] else f"changed (`{base['stateHash']}` -> `{pr['stateHash']}`)"
        lines.extend([
            "",
            f"**Determinism:** `Sequential == Parallel`: `{pr['bitIdentical']}` | `StateHash`: `{pr['stateHash']}` ({hash_match})",
        ])
    else:
        lines.extend([
            "> _Base branch (`main`) comparison unavailable on this run; showing PR benchmark results only._",
            "",
            "#### End-to-End (`50 ms` = 20 Hz budget)",
            "| Stepper | avg | p50 | p95 | p99 | max | Budget |",
            "| :--- | ---: | ---: | ---: | ---: | ---: | ---: |",
            f"| Sequential | {seq_avg:.2f} ms | {pr['sequential']['p50Ms']:.2f} ms | {pr['sequential']['p95Ms']:.2f} ms | {pr['sequential']['p99Ms']:.2f} ms | {pr['sequential']['maxMs']:.2f} ms | {(seq_avg / budget_ms) * 100:.1f}% |",
            f"| Parallel | {par_avg:.2f} ms | {pr['parallel']['p50Ms']:.2f} ms | {pr['parallel']['p95Ms']:.2f} ms | {pr['parallel']['p99Ms']:.2f} ms | {pr['parallel']['maxMs']:.2f} ms | {(par_avg / budget_ms) * 100:.1f}% |",
            "",
            "#### Sequential Per-Phase Breakdown",
            "| Phase | avg (`ms/tick`) | Share |",
            "| :--- | ---: | ---: |",
        ])
        total_ms = pr["phasesMs"]["total"] or 1.0
        for label, key in [
            ("FlowFields", "flowFields"),
            ("Movement", "movement"),
            ("Combat", "combat"),
            ("VisionGrid", "visionGrid"),
            ("Resolution", "resolution"),
            ("SpatialGrid", "spatialGrid"),
            ("Command", "command"),
            ("Economy", "economy"),
            ("**Total**", "total"),
        ]:
            val = pr["phasesMs"][key]
            lines.append(f"| {label} | {val:.3f} ms | {(val / total_ms) * 100:.1f}% |")

        lines.extend([
            "",
            f"**Determinism:** `Sequential == Parallel`: `{pr['bitIdentical']}` | `StateHash`: `{pr['stateHash']}`",
        ])

    return "\n".join(lines) + "\n", warnings, failures


def main() -> int:
    parser = argparse.ArgumentParser(description="Compare BlueSky benchmark JSON outputs.")
    parser.add_argument("--pr", required=True, type=Path)
    parser.add_argument("--base", type=Path, default=None)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--warn-pct", type=float, default=10.0)
    parser.add_argument("--fail-pct", type=float, default=25.0)
    parser.add_argument("--budget-ms", type=float, default=50.0)
    args = parser.parse_args()

    pr_data = json.loads(args.pr.read_text(encoding="utf-8"))
    base_data = None
    if args.base is not None and args.base.exists() and args.base.stat().st_size > 0:
        base_data = json.loads(args.base.read_text(encoding="utf-8"))

    report, _, failures = build_report(pr_data, base_data, args.warn_pct, args.fail_pct, args.budget_ms)
    args.output.write_text(report, encoding="utf-8")
    print(report)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
