"""Compare completed baseline/optimized NWT reuse cases without launching them.

Usage: python autotest/compare_nwt_reuse.py .build/nwt_exact_reuse
"""
from pathlib import Path
import argparse
import hashlib
import json
import re


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def normalized_listing(path):
    return '\n'.join(line for line in path.read_text(errors='replace').splitlines()
                     if not any(label in line for label in (
                         'Run start date and time', 'Run end date and time',
                         'Elapsed run time')))


def compare_case(root, suffix):
    baseline = root / ('baseline' + suffix)
    optimized = root / ('optimized' + suffix)
    for case in (baseline, optimized):
        assert 'Normal termination of simulation' in (case / 'console.log').read_text()
    before = {p.name for p in (baseline / 'output').iterdir() if p.is_file()}
    after = {p.name for p in (optimized / 'output').iterdir() if p.is_file()}
    assert before == after, (before - after, after - before)
    files = []
    for name in sorted(before):
        a, b = baseline / 'output' / name, optimized / 'output' / name
        bit_equal = a.read_bytes() == b.read_bytes()
        equal = bit_equal or (a.suffix.lower() == '.lst' and
                              normalized_listing(a) == normalized_listing(b))
        assert equal, 'Changed model output: ' + name
        files.append(dict(name=name, bytes=a.stat().st_size,
                          byte_identical=bit_equal, model_data_identical=equal,
                          baseline_sha256=sha(a), optimized_sha256=sha(b)))
    listing = (baseline / 'output/UZFtest2.lst').read_text(errors='replace')
    backtracks = 0
    for line in listing.splitlines():
        parts = line.split()
        if len(parts) != 14 or not all(re.fullmatch(r'\d+', p) for p in parts[:6]):
            continue
        if int(parts[0]) > 0 and int(parts[2]) == 0:
            backtracks += 1
    if suffix:
        assert backtracks > 0, 'Backtracking test did not exercise actual retries'
    stats = (optimized / 'reuse_final_stats.txt').read_text()
    routed, hits = map(int, re.findall(r'UZF routed evaluations=(\d+) exact reuse hits=(\d+)', stats)[-1])
    visits, scans = map(int, re.findall(r'connection visits=(\d+) equivalent full-scan entries=(\d+)', stats)[-1])
    assert hits > 0 and visits < scans
    timing = {}
    for name, case in [('baseline', baseline), ('optimized', optimized)]:
        match = re.findall(r'Elapsed run time:\s*([\d.]+) Seconds', (case / 'console.log').read_text())
        timing[name] = float(match[-1])
    return dict(case='strict_backtracking' if suffix else 'supplied_solver',
                model_output_files=len(files), nonempty_output_files=sum(f['bytes'] > 0 for f in files),
                all_model_data_identical=True, actual_backtrack_trials=backtracks,
                UZF_routed_evaluations=routed, UZF_exact_reuse_hits=hits,
                UZF_routing_calls_avoided_percent=100 * hits / (routed + hits),
                SFR_connection_visits=visits, SFR_full_scan_entries=scans,
                SFR_scan_entries_replaced_percent=100 * (1 - visits / scans),
                elapsed_seconds=timing, files=files)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    args = parser.parse_args()
    root = args.root.resolve()
    results = [compare_case(root, suffix) for suffix in ('', '_bt')]
    driver = (root / 'optimized_build/driver_results.log').read_text()
    assert 'UZF bit-exact invalidation test PASS' in driver
    assert 'empty networks: PASS' in driver
    repo = Path(__file__).resolve().parents[1]
    allowed = {'modflow/uzfcell_nwt.f90', 'modflow/gwf2uzf_cell_nwt.f90',
               'modflow/gwfsfrmodule_NWT.f', 'modflow/gwf2sfr7_NWT.f'}
    changed = []
    for prior in (root / 'baseline_src').rglob('*'):
        if not prior.is_file():
            continue
        relative = prior.relative_to(root / 'baseline_src')
        if prior.read_bytes() != (repo / 'GSFLOW/src' / relative).read_bytes():
            changed.append(relative.as_posix())
    assert set(changed) == allowed, changed
    report = dict(passed=True, changed_model_sources=changed,
                  PRMS_coupling_schedule_unchanged=True,
                  original_test_inputs_unchanged=True,
                  original_input_compatibility_note='Isolated copies only: legacy NUZTOP=4 changed to land-surface layer 1; original test aborts with the current cell reader.',
                  backtracking_test_note='Isolated copies only: BACKFLAG=1 and BACKTOL=0.5; other solver settings preserved.',
                  synthetic_driver=driver.strip(), cases=results,
                  timing_note='Single short runs under existing machine load; timings are indicative, not a large-model speedup guarantee.')
    # Verify the supplied test inputs were preserved, except for documented copy adjustments.
    original = repo / 'GSFLOW/data/UZF_testproblem2'
    for prior in (original / 'input').iterdir():
        if not prior.is_file():
            continue
        copied = root / 'baseline/input' / prior.name
        if prior.suffix.lower() == '.uzf':
            a = prior.read_text().splitlines()
            b = copied.read_text().splitlines()
            assert len(a) == len(b)
            assert a[0] == b[0] and a[1].split()[0] == '4' and b[1].split()[0] == '1'
            assert a[1].split()[1:] == b[1].split()[1:] and a[2:] == b[2:]
        else:
            assert prior.read_bytes() == copied.read_bytes(), prior.name
    (root / 'validation_report.json').write_text(json.dumps(report, indent=2))
    for case in results:
        summary = {k: v for k, v in case.items() if k != 'files'}
        print(json.dumps(summary, indent=2))
    print('PASS: targeted driver and all model outputs; source scope and test inputs preserved.')


if __name__ == '__main__':
    main()
