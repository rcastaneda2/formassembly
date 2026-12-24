# Design

**Why.** A testing program needs parallel fixed forms that meet a written blueprint, survive content review and can be explained later. Solvers already exist; the gaps are readable explanations when no form exists, a review loop, and a record.

**In scope (0.1.0).** Pool import and checks, blueprint constraints, IRT and classical targets, one or more parallel forms, passages, enemies, anchors, reuse limits, solving, infeasibility explanations, lock/swap/re-solve, independent checks, predicted statistics, exports, project files and approved versions.

**Out of scope for now.** Multistage and CAT screens, logins and roles, item bank connections, item text preview, QTI.

## Decisions

| Decision | Chosen | Alternatives and why not |
|---|---|---|
| mstATA | Its code is included in the package | Depending on it brings dplyr, rlang and ggplot2 |
| Fixed forms | Own model builder producing mstATA's model object | Treating forms as one-stage panels has no common anchor or per-form soft limits |
| Default solver | HiGHS, then an item-swap polish | HiGHS alone was slow to fine-tune target matching |
| Background work | A second R process and files | `callr`, `future` or `promises` add packages |
| Excel, Word, zip | Written in base R | `openxlsx`, `officer` and `zip` add packages |
| Conditions | Parsed against a short list of operators | `eval()` would let typed text run code on a server |
| Hosting | Normal R session or Shiny server | shinylive cannot start a second process |

## How results are checked

1. `check_forms()` recomputes every requirement from item lists and shares no code with the model builder except condition parsing, eligibility, enemy lists and anchor rounding.
2. Tests compare the optimum with brute force, HiGHS with GLPK, and information functions with numerical derivatives and mstR.
3. Still needed from outside: content specialists comparing these forms with hand-built ones without knowing which is which, and observed statistics after administration.
