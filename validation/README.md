# Validation

Scripts that check ThurstoneLab against ThurMod. Unlike `tests/` (small designs
solved by hand and unfinished declarations), these scripts compare with another
implementation.

| Script | Checks |
| --- | --- |
| `design_equivalence.R` | Linked groups, comparisons and, for unlinked designs, extra blocks needed: `.tl_design()` vs. `metablock()`, `i.name()` and `count.xblocks()` in 200 random designs. The R code shown in the report is run too, and must rebuild the same blocks |
| `estimation_equivalence.R` | The tables of the model against the R code that the report shows, run with ThurMod and lavaan; the RMSEA interval against lavaan's; recovery of the simulated loadings; and `FC` of ThurMod in five unlinked blocks, which must give no scores |
| `scores_equivalence.R` | The scores against a corrected copy of `get.scores()`, and against the traits that generated the example |

Run from the repository root after installing the module as an R package, with
ThurMod and lavaan installed:

```sh
R CMD INSTALL .
Rscript validation/design_equivalence.R
Rscript validation/estimation_equivalence.R
Rscript validation/scores_equivalence.R
```

They also run in the `Validate jamovi module` workflow on every push and pull
request to `main`, and stop it on any failure.

## Results on 2026-12-25 (R 4.6.0, ThurMod 1.1.20, lavaan 0.6.21)

- **Estimation.** Same loadings, correlations and corrected fit as the R code of
  the report, with ULSMV and WLSMV. Example: df = 372, CFI = .998, RMSEA = .005.
- **Recovery.** Standardized loadings against the simulated ones: r = .994, largest
  error .13.
- **`FC`, five unlinked blocks, all positive.** It does not converge, so the module
  gives no scores.
- **Scores.** `get.scores()` of ThurMod 1.1.20 adds the thresholds that lavaan
  subtracts, uses the unique variance of each comparison as that of a statement,
  and stops after two iterations. With the three points corrected, its scores
  equal the module's (largest difference 7e-06).

| Example, scores against the simulated traits | Mean error by trait | 95% intervals that hold the true value |
| --- | --- | --- |
| `get.scores()` as published, 100 persons | −.55 / −.17 / .27 | 94.3% |
| Module, the same 100 persons | .05 / .00 / .08 | 94.3% |
| Module, 1000 persons | −.01 / .02 / .03 | 95.1% |

The example was simulated with the same model that is fitted, so this shows that
the estimation works, not that the model suits real questionnaires.
