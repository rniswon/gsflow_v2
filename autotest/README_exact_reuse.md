# Exact reuse regression checks

The UZF cache reuses routing only when effective inputs and the starting wave generation agree. SFR connection lists retain ascending segment order and rebuild when connectivity changes. The PRMS cache reuses the gravity kernel for unchanged inputs and reservoir states. The PRMS coupling schedule and NWT acceptance criteria are unchanged.

`nwt_exact_reuse_driver.f90` exercises UZF reuse/invalidation and SFR connectivity. `prms_reuse_driver.f90` compares gravity-kernel outputs with reuse disabled/enabled, including changed feedback, storage, parameters, fractions, flags, timesteps, signed zero and cleanup. Compile each separately against the model objects, omitting the main-program object `gsflow_fortran.obj`; use the matching module directory and `/fp:source /fpe:0 /check:bounds`.

`compare_nwt_reuse.py` compares existing UZF_testproblem2 output folders without starting simulations. Its module docstring gives the command and expected folder root.

Prior paired Sagehen checks passed for 3,652 days and a separate 365-day strict-backtracking case (539 actual backtracks). All 14 output files matched in model data; listing runtime timestamps were excluded. Neither case reported convergence failures. PRMS gravity reservoir calculations avoided were 28.19% and 24.72%, respectively. These paired checks included the same empty-snow density initialization guard in both executables. This guard is now included in production source.

Set `GSFLOW_DISABLE_PRMS_REUSE=1` to disable PRMS gravity reuse. Set `GSFLOW_REUSE_REPORT` to a writable file path to collect UZF, SFR and PRMS counters on cleanup.

Local release executables and `.build` validation artifacts are not included with these source changes. The existing repository ignore rules exclude `GSFLOW/bin/gsflow.exe` and the Visual Studio x64 output directory.
