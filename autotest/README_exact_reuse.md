# UZF/SFR reuse and NWT regression checks

Current source retains exact UZF routing reuse and ordered SFR connection lists. PRMS gravity-kernel reuse has been removed by restoring the pre-PRMS `soilzone.f90`, following reported full Carmel behavior not covered by the earlier Sagehen checks. The empty-snow initialization guard is retained.

NWT now ends an ongoing line search when the residual stops improving at double-precision roundoff scale or its damped head correction is at/below the input `HEADTOL`. It recomputes a Newton direction instead of consuming the remaining `MAXBACKITER` retries. This is not a convergence condition and does not relax head or flux tolerances. No hard-coded `1e-7` head cutoff is used. With `IPRNWT>0`, the listing records each early exit. Useful improving steps above `HEADTOL` continue backtracking normally.

MF and SZ iteration reports exclude backtracking passes. SZ counts include calls on passes that advance the solver iteration counter. Actual soilzone calls and the existing raw-pass `mxsziter` cutoff remain unchanged. Totals, averages, maxima, and iteration distributions use these reporting counts.

`nwt_exact_reuse_driver.f90` checks UZF reuse/invalidation and ordered SFR connectivity. `nwt_backtrack_stagnation_driver.f90` checks flat, increasing, roundoff-level and improving residuals, first-iteration handling, and input-dependent head scales. Compile these separately against matching model objects, excluding `gsflow_fortran.obj`, with `/fp:source /fpe:0 /check:bounds`.

`make_iteration_reporting_driver.py OUTPUT.f` generates a standalone test from the actual production accounting and reporting blocks. Compile the generated fixed-form source with line length 132 and bounds checks. It covers retries, soilzone cutoff, counts/totals/maxima, no-backtracking steps, and zero-SZ steps. The generator performs filesystem operations only; it does not start a compiler or model.

`compare_nwt_reuse.py` compares existing UZF_testproblem2 outputs without starting simulations. Its docstring describes the expected layout. Prior bit-equality results concern unchanged solver logic; the intentional line-search change may alter iteration paths and numerical results within solver tolerances.

Set `GSFLOW_REUSE_REPORT` to a writable file path for UZF/SFR cleanup counters. `GSFLOW_DISABLE_PRMS_REUSE` is no longer used. Local build/run artifacts remain under `.build`; ignored executables must be built and installed separately.

`compare_backtrack_stagnation.py BUILD_ROOT` validates completed ordinary and strict-cap regression cases, including model output comparisons and retry diagnostics. It performs no model launches. The local release check passed all three driver tests and six model cases: 16 no-backtracking data files were byte-identical, and 16 data files were identical between strict retry caps of 100 and 1000. These checks are not a full Carmel validation.
