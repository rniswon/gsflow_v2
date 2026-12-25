"""Check completed UZF/SFR stagnation regressions; never launches models.

Usage: python autotest/compare_backtrack_stagnation.py BUILD_ROOT
Expected cases: reference_plain, candidate_plain, reference_bt, candidate_bt,
candidate_stall100, candidate_stall1000. Logs and output folders are retained.
"""
from pathlib import Path
import argparse
import hashlib
import json
import math
import re


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def normalized_listing(path):
    ignored = ("Run start date and time", "Run end date and time", "Elapsed run time")
    return [line.rstrip() for line in path.read_text(errors="replace").splitlines()
            if not any(label in line for label in ignored)]


def case_summary(path):
    assert "Normal termination of simulation" in (path / "console.log").read_text()
    text = (path / "output/UZFtest2.lst").read_text(errors="replace")
    assert not re.search(r"FAILURE TO MEET SOLVER|FAILED TO CONVERGE", text, re.I)
    retries = []
    for line in text.splitlines():
        parts = line.split()
        if (len(parts) == 14 and all(re.fullmatch(r"\d+", x) for x in parts[:6])
                and int(parts[0]) > 0 and int(parts[2]) == 0):
            retries.append(int(parts[0]))
    guards = re.findall(r"ending stalled backtracking after (\d+) retries;.*?"
                        r"Head step=\s*([-+0-9.Ee]+), residual=\s*([-+0-9.Ee]+)", text)
    budgets = [abs(float(v)) for v in re.findall(
        r"PERCENT DISCREPANCY\s*=\s*([-+0-9.Ee]+)", text)]
    return {"normal_termination": True, "backtrack_rows": len(retries),
            "maximum_retry": max(retries, default=0),
            "guarded_restarts": len(guards),
            "maximum_guarded_retry": max((int(g[0]) for g in guards), default=0),
            "maximum_abs_printed_budget_percent": max(budgets, default=0),
            "runtime": json.loads((path / "run_status.json").read_text(encoding="utf-8-sig"))}


def compare_data(a, b, listing=False):
    before = {p.name: p for p in (a / "output").iterdir() if p.is_file()}
    after = {p.name: p for p in (b / "output").iterdir() if p.is_file()}
    assert before.keys() == after.keys()
    compared = []
    for name, p in sorted(before.items()):
        q = after[name]
        if p.suffix.lower() == ".lst":
            if listing:
                assert normalized_listing(p) == normalized_listing(q), name
            continue
        assert digest(p) == digest(q), name
        compared.append(name)
    return compared


def gage_flow_changes(a, b):
    def rows(path):
        result = []
        for line in path.read_text().splitlines():
            try:
                fields = [float(x) for x in line.split()]
            except ValueError:
                continue
            if len(fields) >= 3:
                assert all(math.isfinite(x) for x in fields)
                result.append(fields)
        return result
    changes = []
    for p in sorted((a / "output").iterdir()):
        if not re.search(r"\.sg\d+$", p.name):
            continue
        x, y = rows(p), rows(b / "output" / p.name)
        assert len(x) == len(y) and len(x) > 0
        assert all(u[0] == v[0] for u, v in zip(x, y))
        peak = max(abs(u[2]) for u in x)
        difference = max(abs(u[2] - v[2]) for u, v in zip(x, y))
        changes.append({"file": p.name, "samples": len(x),
                        "max_abs_flow_change": difference,
                        "relative_to_reference_peak": difference / peak if peak else None})
    return changes


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    args = parser.parse_args()
    root = args.root.resolve()
    cases = root / "cases"
    names = ("reference_plain", "candidate_plain", "reference_bt", "candidate_bt",
             "candidate_stall100", "candidate_stall1000")
    summaries = {name: case_summary(cases / name) for name in names}
    assert summaries["reference_bt"]["backtrack_rows"] > 0
    unchanged = compare_data(cases / "reference_plain", cases / "candidate_plain", listing=True)
    cap_independent = compare_data(cases / "candidate_stall100", cases / "candidate_stall1000")
    for cap in (100, 1000):
        s = summaries["candidate_stall" + str(cap)]
        assert s["guarded_restarts"] > 0
        assert s["maximum_retry"] < 100
        assert s["maximum_guarded_retry"] < 100
    guard_log = (root / "build/stagnation_driver_results.log").read_text()
    reuse_log = (root / "build/nwt_driver_results.log").read_text()
    report_log = (root / "build/iteration_reporting_results.log").read_text()
    assert "PASS" in guard_log and "PASS" in reuse_log and "PASS" in report_log
    result = {"passed": True, "cases": summaries,
              "plain_byte_identical_files": unchanged,
              "plain_listing_identical_except_runtime_metadata": True,
              "strict_cap_100_vs_1000_byte_identical_files": cap_independent,
              "backtracking_gage_flow_changes": gage_flow_changes(
                  cases / "reference_bt", cases / "candidate_bt"),
              "stagnation_driver": guard_log.strip(), "reuse_driver": reuse_log.strip(),
              "reporting_driver": report_log.strip(),
              "scope": "Small synthetic MODFLOW-only regression; not full Carmel validation. Printed budget ranges are reported, not used as a scientific acceptance claim."}
    (root / "validation_report.json").write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
