# Validation

Scripts that check ThurstoneLab against ThurMod. Unlike `tests/` (small designs
solved by hand and unfinished declarations), these scripts compare with another
implementation.

| Script | Checks |
| --- | --- |
| `design_equivalence.R` | Linked groups, comparisons and, for unlinked designs, extra blocks needed: `.tl_design()` vs. `metablock()`, `i.name()` and `count.xblocks()` in 200 random designs. The R code shown in the report is run too, and must rebuild the same blocks |
| `estimation_equivalence.R` | The tables of the model against the R code that the report shows, run with ThurMod and lavaan; the RMSEA interval against lavaan's; recovery of the simulated loadings; and `FC` of ThurMod in five unlinked blocks, which must give no scores |
| `formats_equivalence.R` | Blocks of two, three and four, linked or not, in every complete format: the tables against the R code of the report; the other models against `fit.lavaan()`; and the probabilities of the orders against mvtnorm |
| `partial_formats.R` | Bias and coverage in simulated data where the module uses its own methods: unknown comparisons and repeated statements |
| `group_comparison.R` | The differences between groups against a joint model in lavaan; false alarms, detections and coverage in simulated groups; and the precision along the trait against the real error of simulated persons |
| `simulation_equivalence.R` | The fast estimation of the simulation against lavaan, with 100, 300 and 1000 persons; the R code of the plan; and the number of blocks that it advises, with other persons |
| `scores_equivalence.R` | The scores against a corrected copy of `get.scores()`, and against the traits that generated the example |

Run from the repository root after installing the module as an R package, with
ThurMod and lavaan installed:

```sh
R CMD INSTALL .
Rscript validation/design_equivalence.R
Rscript validation/estimation_equivalence.R
Rscript validation/scores_equivalence.R
Rscript validation/formats_equivalence.R
Rscript validation/partial_formats.R
Rscript validation/group_comparison.R
Rscript validation/simulation_equivalence.R
```

They also run in the `Validate jamovi module` workflow on every push and pull
request to `main`, and stop it on any failure.

## Results on 2026-12-25 (R 4.6.0, ThurMod 1.1.20, lavaan 0.6.21)

- **Estimation.** Same loadings, correlations and corrected fit as the R code of
  the report, with ULSMV and WLSMV. Example: df = 372, CFI = .998, RMSEA = .005.
- **Recovery.** Standardized loadings against the simulated ones: r = .994, largest
  error .13.
- **`FC`, five unlinked blocks, all positive.** It converges with an excellent fit
  (CFI = 1), but no loading of one trait can be told apart from zero, so the module
  gives no scores.
- **Sizes, formats and models.** Same results as ThurMod and lavaan in the nine
  combinations of design and format, and in lmean, uc, simple2, simple3 and simple5. ThurMod's
  simple3 fixes one variance; with unlinked blocks each group needs one, which the
  module adds.
- **Repeated statements.** With known parameters, the 95% intervals of the scores hold
  the true trait 90% (16 blocks) and 86% (24 blocks) of the time without the correction,
  and 95% with it.
- **Scores.** `get.scores()` of ThurMod 1.1.20 adds the thresholds that lavaan
  subtracts, uses the unique variance of each comparison as that of a statement,
  and stops after two iterations. With the three points corrected, its scores
  equal the module's (largest difference 7e-06).

| Example, scores against the simulated traits | Mean error by trait | 95% intervals that hold the true value |
| --- | --- | --- |
| `get.scores()` as published, 100 persons | −.55 / −.17 / .27 | 94.3% |
| Module, the same 100 persons | .05 / .00 / .08 | 94.3% |
| Module, 1000 persons | −.01 / .02 / .03 | 95.1% |

Ten simulated samples of 1000 persons for each partial format, three traits:

| Format | Bias of the loadings | Typical error | Coverage of the loadings | Coverage of the scores |
| --- | --- | --- | --- | --- |
| Most/least, 6 blocks of four | 0.005 | 0.042 | 95.4% | 94.0% |
| Single choice, 10 blocks of three | 0.008 | 0.072 | 98.3% | 94.0% |
| Single choice, 6 blocks of four | 0.010 | 0.083 | 94.1% | 93.6% |

## Precision and comparison between groups, 2026-12-26

- **Precision along the trait.** With 5000 to 6000 simulated persons, the line differs
  by less than .03 from the standard errors of the persons with that score, and by less
  than .05 from their real error.
- **Joint model.** With the nine blocks that work the same in the example of two groups,
  the module and a multiple-group model in lavaan give differences in means of .58 and
  .53, −.04 and −.03, and −.05 and −.03, and ratios of standard deviations of 1.19 and
  1.21, .96 and .95, and 1.03 and 1.00.

Simulated pairs of groups, ten blocks of three and three traits. *Usable* are the pairs
in which both groups gave a solution that can be compared; the rest is computed with
them.

| Persons per group | Difference in the statements | Usable | A block flagged by mistake | Changed block found | Coverage of the 95% intervals |
| --- | --- | --- | --- | --- | --- |
| 250 | None | 76 of 100 | 2.6% | | 93–97% |
| 500 | None | 98 of 100 | 2% | | 93–97% |
| 500 | One threshold, 0.5 | 58 of 60 | 1.7% | 95% | 88–98% |
| 1000 | One loading, 60% lower | 60 of 60 | 3.3% | 87% | 92–100% |

The intervals are those of the differences in means and ratios of standard deviations.
Equal loadings were rejected in none of the 98 pairs of 500 without a difference, so that
overall test is conservative; equal thresholds were rejected in 5.1%.

With three blocks changed in 500 persons per group, 2.4 of the 3 were found on average,
and the difference in the first trait came out as .47 instead of .40: several blocks that
change together bias the comparison.

- **Real data.** With random halves of the HEXACO-60 samples (about 270 persons per
  group, 60 statements), 4 of 8 pairs could be compared and no block was flagged, which
  is right, because the halves do not differ. The other 4 were withheld because one
  group had no usable solution. There was no real group variable to try.

## Simulation and sample size, 2026-12-26

Five samples of each of 12 combinations of design (blocks of two, three and four, and
linked) and size (100, 300 and 1000 persons):

- **Estimation.** Loadings and correlations equal lavaan's (largest difference 9e-07), and
  so do the standard errors (6e-07), from 7 to more than 100 times faster. If nobody gave
  one of the joint answers to two comparisons, lavaan replaces that zero by a half and its
  errors differ: up to 24% with 100 persons and 3% with 300.
- **Usable solutions.** The same decision as the main analysis in 59 of 60 samples.
- **R code.** It runs with blocks of two, three and four, and its loadings correlate .97 to
  .996 with the assumed ones.
- **Blocks advised for a reliability of .75.** 10 with a third of reverse-keyed statements
  and 26 without any; with 4000 other persons they gave .756 and .763.

The syntax for Mplus was only checked as text (order of the comparisons and signs of the
starting values): Mplus was not available to run it.

## What this shows

The example was simulated with the same model that is fitted, so this shows that
the estimation works, not that the model suits real questionnaires.
