"""Generate a reporting regression driver from current production source.

Usage: python autotest/make_iteration_reporting_driver.py OUTPUT.f
Compile OUTPUT.f with bounds checking and fixed-source line length 132.
The script uses only filesystem operations and does not launch a compiler.
"""
from pathlib import Path
import argparse

HARNESS = """      MODULE REPORT_TEST
      IMPLICIT NONE
      INTEGER, PARAMETER :: ACTIVE=1, DEBUG_less=-1, ITDIM=80
      INTEGER :: gsflag=1, II, Maxgziter=0, Iter_cnt(ITDIM)=0
      INTEGER :: Max_sziters=0, ITREAL2, Mfiter_cnt(ITDIM)=0
      INTEGER :: Iterations=0, KKITER, Max_iters=0, Print_debug=0
      INTEGER :: Nowyear=2000, Nowmonth=1, Nowday=1
      INTEGER :: KKPER=1, KKSTP=1, Timestep=1, Sziters=0
      INTEGER :: Solver_iters_before
      LOGICAL :: Szcomputed
      CONTAINS
      SUBROUTINE ACCOUNT_SZ()
@@ACCOUNT@@      END SUBROUTINE ACCOUNT_SZ
      SUBROUTINE REPORT_STEP()
@@REPORT@@      END SUBROUTINE REPORT_STEP
      SUBROUTINE SIMULATE_PASS(next_iter,called)
      INTEGER, INTENT(IN) :: next_iter
      LOGICAL, INTENT(IN) :: called
      Solver_iters_before=ITREAL2
      Szcomputed=called
      ITREAL2=next_iter
      CALL ACCOUNT_SZ()
      END SUBROUTINE SIMULATE_PASS
      END MODULE REPORT_TEST
      PROGRAM CHECK_REPORT
      USE REPORT_TEST
      IMPLICIT NONE
      INTEGER :: j
! Three solver steps, two backtracks, one final convergence check.
      ITREAL2=0
      CALL SIMULATE_PASS(1,.TRUE.)
      CALL SIMULATE_PASS(1,.TRUE.)
      CALL SIMULATE_PASS(2,.TRUE.)
      CALL SIMULATE_PASS(2,.TRUE.)
      CALL SIMULATE_PASS(3,.TRUE.)
      CALL SIMULATE_PASS(3,.TRUE.)
      IF (Maxgziter.NE.3.OR.Sziters.NE.3) STOP 1
      KKITER=6
      CALL REPORT_STEP()
      IF (Max_sziters.NE.3.OR.Iter_cnt(3).NE.1) STOP 2
! Cutoff after three raw passes: count two SZ solver iterations,
! even though the solver subsequently advances to step four.
      Maxgziter=0
      ITREAL2=0
      Nowday=1
      CALL SIMULATE_PASS(1,.TRUE.)
      CALL SIMULATE_PASS(1,.TRUE.)
      CALL SIMULATE_PASS(2,.TRUE.)
      CALL SIMULATE_PASS(3,.FALSE.)
      CALL SIMULATE_PASS(4,.FALSE.)
      IF (Maxgziter.NE.2.OR.Sziters.NE.5) STOP 3
      CALL REPORT_STEP()
      IF (Max_sziters.NE.3.OR.Iter_cnt(2).NE.1) STOP 4
! Non-NWT/no-backtracking counts are unchanged.
      Maxgziter=0
      ITREAL2=0
      DO j=1,5
        CALL SIMULATE_PASS(j,.TRUE.)
      ENDDO
      IF (Maxgziter.NE.5.OR.Sziters.NE.10) STOP 5
      CALL REPORT_STEP()
      IF (Max_sziters.NE.5.OR.Iter_cnt(5).NE.1) STOP 6
! A step with no soilzone computation reports zero, without bin 0.
      Maxgziter=0
      ITREAL2=0
      CALL SIMULATE_PASS(1,.FALSE.)
      CALL REPORT_STEP()
      IF (SUM(Iter_cnt).NE.3.OR.Sziters.NE.10) STOP 7
      PRINT *, 'PASS: SZ retries, cutoff, totals, maxima, zero step'
      END PROGRAM CHECK_REPORT
"""

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    root = Path(__file__).resolve().parents[1]
    source = (root / "GSFLOW/src/gsflow/gsflow_modflow.f").read_text()
    start = source.index("            IF ( Szcomputed .AND.\n")
    end = source.index("C\nC7C2C---IF CONVERGENCE", start)
    accounting = source[start:end]
    start = source.index("      IF ( gsflag==ACTIVE ) THEN\n        IF ( Maxgziter>0 ) THEN")
    end = source.index("      END SUBROUTINE MFNWT_OCBUDGET", start)
    reporting = source[start:end]
    args.output.write_text(HARNESS.replace("@@ACCOUNT@@", accounting).replace("@@REPORT@@", reporting))
    print(args.output)

if __name__ == "__main__":
    main()
