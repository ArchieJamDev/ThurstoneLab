# Validation

Scripts that check ThurstoneLab against ThurMod. Unlike `tests/` (small designs
solved by hand and unfinished declarations), these scripts compare with another
implementation.

| Script | Checks |
| --- | --- |
| `design_equivalence.R` | Linked groups, comparisons and, for unlinked designs, extra blocks needed: `.tl_design()` vs. `metablock()`, `i.name()` and `count.xblocks()` in 200 random designs. The R code shown in the report is run too, and must rebuild the same blocks |
| `thurmod_viability.R` | Whether ThurMod and lavaan can estimate blocks of three, which the next version needs |

Run from the repository root after installing the module as an R package, with
ThurMod and lavaan installed:

```sh
R CMD INSTALL .
Rscript validation/design_equivalence.R
Rscript validation/thurmod_viability.R
```

Both also run in the `Validate jamovi module` workflow on every push and pull
request to `main`, and stop it on any failure.

## Results on 2026-12-25 (R 4.6.0, ThurMod 1.1.20, lavaan 0.6.21)

| Design | Converges | Trait correlations (SE) | Signs of the loadings | Corrected fit |
| --- | --- | --- | --- | --- |
| `FC` of ThurMod, 5 unlinked blocks, all statements positive | No (16 s) | – | – | – |
| `FC` of ThurMod, 7 linked blocks, all statements positive | Yes (3 s) | .11 (.41), −.19 (.57), .04 (.30) | 15 of 15 | df = 171, RMSEA = 0, CFI = 1 |
| Bundled example, 10 unlinked blocks, one reverse-keyed statement each | Yes (7 s) | .02 (.06), .02 (.06), −.04 (.06) | 30 of 30 | df = 372, RMSEA = .005, CFI = .998 |

The bundled example was simulated with uncorrelated traits and with the same
model that is fitted, so this shows that the estimation works, not that the
model suits real questionnaires.
