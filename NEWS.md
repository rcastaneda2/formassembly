# formassembly 0.1.0

First version.

* Fixed: on Windows the app closed as soon as a run started, because the solver log was locked.
* Fixed: on Windows R crashed when solves with different numbers of threads ran in one session. The first number is now kept.
* Fixed: SYMPHONY solutions found before the time limit were discarded.

Changes to the code taken from mstATA 0.1.0:

* `dplyr`, `rlang` and `ggplot2` are no longer used. `plot_tif()`, `plot_panel_tif()` and `plot_panel_tcc()` draw with base graphics and return the plotted data.
* `use_highs()` keeps a solution found before the time limit (status `"FEASIBLE"`); it used to be discarded. It also returns the optimality gap and bound.
* `solve_model()` has new arguments `mip_gap`, `mip_abs_gap`, `seed` and `threads`. Defaults are unchanged.
* The mstATA vignettes are not included.
