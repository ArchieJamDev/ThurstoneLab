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
| `group_designs.R` | False alarms, changed blocks found and coverage at 95% of the comparison between groups, in five designs, two sizes and none, one or three changed blocks; and what starting from the solution of all the persons changes |
| `group_comparison.R` | The differences between groups against a joint model in lavaan, and the precision along the trait against the real error of simulated persons |
| `simulation_equivalence.R` | The fast estimation of the simulation against lavaan, with 100, 300 and 1000 persons; the R code of the plan; and the number of blocks that it advises, with other persons |
| `scores_equivalence.R` | The scores against a corrected copy of `get.scores()`, and against the traits that generated the example |

Run from the repository root after installing the module as an R package, with
ThurMod and lavaan installed:

```sh
R CMD INSTALL .
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1  # the scripts already use every core
Rscript validation/design_equivalence.R
Rscript validation/estimation_equivalence.R
Rscript validation/scores_equivalence.R
Rscript validation/formats_equivalence.R
Rscript validation/partial_formats.R
Rscript validation/group_comparison.R
Rscript validation/group_designs.R
Rscript validation/simulation_equivalence.R
```

They also run in the `Validate jamovi module` workflow on every pull request and every push
to `main`, in three groups at the same time, and stop it on any failure.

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

The results of the partial formats are below, with the date of the current method.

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

## Unknown comparisons, 2026-12-27 (R 4.6.2, ThurMod 1.1.20, lavaan 0.7-4)

`partial_formats.R 40`: 40 simulated samples of 1000 persons per format, three traits. The
chain has from 300 to 600 completions; *worth* is the average of the fewest and of the most
independent completions among the loadings and correlations.

| Format | Usable | Bias of the loadings | Typical error | Coverage of the loadings | Coverage of the correlations | Bias of the correlations | Coverage of the scores | Completions: worth | At a limit |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Most/least, 6 blocks of four | 40 of 40 | .003 | .043 | 95.4% | 97.5% | .003 | 94.1% | 300: 85 to 241 | 3% |
| Single choice, 10 blocks of three | 39 of 40 | .012 | .068 | 97.4% | 88.0% | .025 | 93.8% | 500: 10 to 138 | 81% |
| Single choice, 6 blocks of four | 40 of 40 | .007 | .076 | 97.3% | 94.2% | −.009 | 94.0% | 590: 7 to 114 | 79% |

The intervals of the correlations between traits fall short with a single choice in blocks of
three: 88% instead of 95%, with a simulation error of about 3 points.

The same chains pooled as if their first 300 completions were independent, as before this date:

| Format | Samples | Loadings, before and now | Correlations, before and now | Half width of the loadings, before and now |
| --- | --- | --- | --- | --- |
| Most/least, 6 blocks of four | 41 | 95.5% and 95.5% | 97.6% and 97.6% | .088 and .088 |
| Single choice, 10 blocks of three | 32 | 96.9% and 97.2% | 87.5% and 87.5% | .160 and .170 |
| Single choice, 6 blocks of four | 25 | 93.7% and 98.0% | 92.0% and 93.3% | .170 and .195 |

## Comparison between groups in many designs, 2026-12-27

`group_designs.R`: 100 pairs of groups per case. The fast estimation without lavaan gave the
same parameters and errors as the module (largest difference 2e-07). Percentages, except the
bias. The simulation error of a coverage is about 1 to 2 points in each case.

| Design (block size x blocks) | Persons per group | Blocks changed | Usable | False alarms | Changed found | Coverage, means | Coverage, SDs | Bias of the means |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 2 x 15, 3 traits | 200 | 0 | 94 | 1 |  | 96 | 95 | .015 |
| 2 x 15, 3 traits | 200 | 1 | 93 | 2 | 10 | 94 | 95 | −.037 |
| 2 x 15, 3 traits | 200 | 3 | 96 | 2 | 25 | 89 | 96 | .085 |
| 2 x 15, 3 traits | 500 | 0 | 100 | 2 |  | 95 | 97 | .006 |
| 2 x 15, 3 traits | 500 | 1 | 100 | 2 | 86 | 96 | 93 | .001 |
| 2 x 15, 3 traits | 500 | 3 | 100 | 2 | 53 | 78 | 94 | .081 |
| 3 x 10, 2 traits | 200 | 0 | 84 | 10 |  | 96 | 95 | .012 |
| 3 x 10, 2 traits | 200 | 1 | 85 | 5 | 76 | 95 | 96 | .014 |
| 3 x 10, 2 traits | 200 | 3 | 85 | 2 | 47 | 95 | 94 | .033 |
| 3 x 10, 2 traits | 500 | 0 | 98 | 1 |  | 96 | 96 | −.002 |
| 3 x 10, 2 traits | 500 | 1 | 99 | 3 | 100 | 97 | 91 | .006 |
| 3 x 10, 2 traits | 500 | 3 | 98 | 2 | 93 | 95 | 94 | .005 |
| 3 x 10, 3 traits | 200 | 0 | 86 | 3 |  | 97 | 96 | −.010 |
| 3 x 10, 3 traits | 200 | 1 | 80 | 1 | 38 | 94 | 96 | −.008 |
| 3 x 10, 3 traits | 200 | 3 | 77 | 4 | 51 | 91 | 94 | −.005 |
| 3 x 10, 3 traits | 500 | 0 | 99 | 5 |  | 96 | 93 | .006 |
| 3 x 10, 3 traits | 500 | 1 | 99 | 4 | 98 | 95 | 94 | −.002 |
| 3 x 10, 3 traits | 500 | 3 | 100 | 1 | 97 | 95 | 94 | −.008 |
| 4 x 8, 2 traits | 200 | 0 | 99 | 7 |  | 91 | 95 | −.001 |
| 4 x 8, 2 traits | 200 | 1 | 99 | 7 | 54 | 94 | 95 | −.003 |
| 4 x 8, 2 traits | 200 | 3 | 100 | 4 | 67 | 92 | 92 | −.005 |
| 4 x 8, 2 traits | 500 | 0 | 100 | 3 |  | 96 | 96 | .011 |
| 4 x 8, 2 traits | 500 | 1 | 100 | 2 | 100 | 95 | 96 | .005 |
| 4 x 8, 2 traits | 500 | 3 | 100 | 2 | 99 | 96 | 96 | −.007 |
| 4 x 8, 3 traits | 200 | 0 | 99 | 2 |  | 96 | 93 | .011 |
| 4 x 8, 3 traits | 200 | 1 | 99 | 3 | 52 | 95 | 96 | −.004 |
| 4 x 8, 3 traits | 200 | 3 | 100 | 2 | 60 | 92 | 93 | −.005 |
| 4 x 8, 3 traits | 500 | 0 | 100 | 4 |  | 94 | 96 | .000 |
| 4 x 8, 3 traits | 500 | 1 | 100 | 5 | 99 | 94 | 95 | .004 |
| 4 x 8, 3 traits | 500 | 3 | 100 | 2 | 96 | 95 | 96 | −.001 |

- With 500 persons and at most one changed block, the coverage is 95.6% for the means and 94.8%
  for the standard deviations, and 3.1% of the pairs had a false alarm.
- With three changed blocks it falls to 91.7%, and to 78% with blocks of two.
- Starting from the solution of all the persons changed nothing measurable in 750 pairs, and
  neither did the old rule that kept any impossible variance of a group.

## What this shows

The example was simulated with the same model that is fitted, so this shows that
the estimation works, not that the model suits real questionnaires.
