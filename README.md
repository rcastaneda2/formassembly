# formassembly

An R package and Shiny app that builds parallel fixed test forms from an item pool.

## Install and start

```r
install.packages(c("shiny", "highs"))
install.packages("path/to/formassembly_0.1.0.tar.gz", repos = NULL, type = "source")
formassembly::run_app()
```

`shiny` and `highs` are the only packages installed besides what they need themselves; `Matrix` ships with R. The app needs a normal R session or server. It does not run under shinylive, because solving happens in a second R process.

Other solvers (`Rglpk`, `lpSolveAPI`, `Rsymphony`, `gurobi`) appear in the app if they are already installed.

## In code

```r
library(formassembly)
pool   <- demo_pool()                       # or read_pool("items.xlsx")
target <- target_values(pool, -2:2, length = 40)
spec   <- form_spec(3, 40,
  constraints = rbind(
    constraint("Algebra", min = 8, max = 10, condition = 'content == "Algebra"'),
    constraint("Passages", "passages", min = 2, max = 2)),
  objective = target_match(target$theta, target$info, target$tcc),
  anchor = list(mode = "choose", n = 10))
result <- assemble_forms(pool, spec)
result$check                                # every requirement, recomputed
export_report("report.docx", pool, result)
```

If `result$status` is `"infeasible"`, `explain_infeasible(pool, spec)` names the conflicting requirements and a small change that works.

## Limits of this version

- Fixed forms only in the app. The multistage functions from mstATA are available in code (`mst_design()`, `onepanel_spec()` and so on).
- One person at a time per project file. No logins, roles or shared database.
- The approval checksum catches accidental change. It is not a security control.
- Predicted scores and reliability assume the item parameters are correct and ability is normal.

## Included code

`R/mstata_*.R`, `data/` and `tests/testthat/test-mstata-*.R` come from [mstATA](https://github.com/Hongchen030/mstATA) 0.1.0 by Hong Chen, MIT License. See `inst/COPYRIGHTS` and `NEWS.md`.
