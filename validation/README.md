# Validation

Scripts that check ThurstoneLab against ThurMod. Unlike `tests/` (small designs
solved by hand and unfinished declarations), these scripts compare with another
implementation, with simulated parameters or with the figures that the documents give.

| Script | Checks |
| --- | --- |
| `design_equivalence.R` | Linked groups, comparisons and, for unlinked designs, extra blocks needed: `.tl_design()` vs. `metablock()`, `i.name()` and `count.xblocks()` in 200 random designs. The R code shown in the report is run too, and must rebuild the same blocks |
| `estimation_equivalence.R` | The tables of the model against the R code that the report shows, run with ThurMod and lavaan; the RMSEA interval against lavaan's; recovery of the simulated loadings; and `FC` of ThurMod in five unlinked blocks, which must give no scores |
| `formats_equivalence.R` | Blocks of two, three and four, linked or not, in every complete format: the tables against the R code of the report; the other models against `fit.lavaan()`; and the probabilities of the orders against mvtnorm |
| `partial_formats.R` | Bias and coverage in simulated data where the module uses its own methods: unknown comparisons and repeated statements |
| `chain_dependence.R` | How far apart two completions of the unknown comparisons must be to be independent |
| `documented_examples.R` | The figures that the README, the manual and `data/README.md` give for the examples, the real data and the default plan |
| `real_halves.R` | False alarms of the comparison between groups in random halves of the real data |
| `timings.R` | Time and memory by size, the reason for the limits. It checks nothing: the figures depend on the computer |
| `group_designs.R` | False alarms, changed blocks found and coverage at 95% of the comparison between groups, in five designs, two sizes and none, one or three changed blocks, and with a changed loading; and what starting from the solution of all the persons changes |
| `group_comparison.R` | The differences between groups against a joint model in lavaan, and the precision along the trait against the real error of simulated persons |
| `simulation_equivalence.R` | The fast estimation of the simulation against lavaan, with 100, 300 and 1000 persons; the R code of the plan; and the number of blocks that it advises, with other persons |
| `scores_equivalence.R` | The scores against a corrected copy of `get.scores()`, and against the traits that generated the example |

Run from the repository root after installing the module as an R package, with
ThurMod and lavaan installed:

```sh
R CMD INSTALL .
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1  # the scripts already use every core
Rscript validation/design_equivalence.R
Rscript validation/documented_examples.R
Rscript validation/estimation_equivalence.R
Rscript validation/scores_equivalence.R
Rscript validation/formats_equivalence.R
Rscript validation/partial_formats.R
Rscript validation/chain_dependence.R
Rscript validation/group_comparison.R
Rscript validation/group_designs.R
Rscript validation/real_halves.R
Rscript validation/simulation_equivalence.R
```

They also run in the `Validate jamovi module` workflow on every pull request and every push
to `main`, in groups at the same time, and stop it on any failure. `timings.R` is the exception.

## Where each figure comes from

The workflow uses few samples, enough to notice a mistake. The figures of this page, of the
manual and of [`docs/reviews/`](../docs/reviews/) come from longer runs, whose complete output
is in [`results/`](results/), with the command, the date and the versions in its first lines.
To repeat one, and replace its file:

```sh
Rscript validation/record.R partial_formats 40    # 40 samples per format
Rscript validation/record.R group_designs 100     # 100 pairs of groups per case
Rscript validation/record.R real_halves 5         # 5 pairs of halves per version
Rscript validation/record.R <script>              # the others need no number
```

The seeds are fixed, so the same versions give the same figures, except the times.
`results/timings_plain.txt` is `timings.R` with the reference matrix library instead of OpenBLAS.

No script gives the times measured inside jamovi (the first table of section 9 of the manual and
the Quick Start): they were taken with jamovi on the computers that the text names. The
number of checks that passed on each platform is in the logs of `Build the jamovi module`.

## Results on 2026-12-27 (R 4.6.2, ThurMod 1.1.20, lavaan 0.7-4)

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
  equal the module's (largest difference 1e-05).

| Example, scores against the simulated traits | Mean error by trait | 95% intervals that hold the true value |
| --- | --- | --- |
| `get.scores()` as published, 100 persons | −.55 / −.17 / .27 | 94.3% |
| Module, the same 100 persons | .05 / .00 / .08 | 94.3% |
| Module, 1000 persons | −.01 / .02 / .03 | 95.1% |

The results of the partial formats are below, with the date of the current method.

## Precision, joint model and real halves, 2026-12-27

- **Precision along the trait.** With 6000 simulated persons, the line differs
  by less than .03 from the standard errors of the persons with that score, and by less
  than .05 from their real error.
- **Joint model.** With the nine blocks that work the same in the example of two groups,
  the module and a multiple-group model in lavaan give differences in means of .578 and
  .566, −.039 and −.038, and −.051 and −.045, and ratios of standard deviations of 1.189
  and 1.209, .963 and .955, and 1.031 and 1.000.

- **Real data.** With random halves of the HEXACO-60 samples (`real_halves.R 5`: about 270
  persons per group, 60 statements), 8 of 20 pairs could be compared; in the others one half
  had no usable solution. In one of the 8 some block was flagged. The halves only differ by
  chance, so it is a false alarm; with a rate of 5%, one or more in 8 pairs is expected one
  time in three.

## Simulation and sample size, 2026-12-27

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

The same chains pooled as version 1.1.0 did, with their first 300 completions as if they were
independent:

| Format | Samples | Loadings, before and now | Correlations, before and now | Half width of the loadings, before and now |
| --- | --- | --- | --- | --- |
| Most/least, 6 blocks of four | 40 | 95.4% and 95.4% | 97.5% and 97.5% | .088 and .088 |
| Single choice, 10 blocks of three | 39 | 97.3% and 97.4% | 88.0% and 88.0% | .162 and .171 |
| Single choice, 6 blocks of four | 40 | 94.2% and 97.3% | 93.3% and 94.2% | .171 and .195 |

## Comparison between groups in many designs, 2026-12-27

`group_designs.R 100`: 100 pairs of groups per case. The fast estimation without lavaan gave the
same parameters and errors as the module (largest difference 2e-07). Percentages, except the
bias. The simulation error of a coverage is about 1 to 2 points in each case.

| Design (block size x blocks) | Persons per group | Blocks changed | Usable | False alarms | Changed found | Coverage, means | Coverage, SDs | Bias of the means |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 2 x 15, 3 traits | 200 | 0 | 93 | 0 |  | 97 | 95 | .00 |
| 2 x 15, 3 traits | 200 | 1 | 98 | 2 | 16 | 95 | 93 | −.03 |
| 2 x 15, 3 traits | 200 | 3 | 94 | 2 | 28 | 82 | 96 | .11 |
| 2 x 15, 3 traits | 500 | 0 | 100 | 1 |  | 96 | 95 | .00 |
| 2 x 15, 3 traits | 500 | 1 | 100 | 2 | 80 | 94 | 93 | −.01 |
| 2 x 15, 3 traits | 500 | 3 | 100 | 3 | 54 | 78 | 94 | .07 |
| 3 x 10, 2 traits | 200 | 0 | 87 | 10 |  | 94 | 95 | −.01 |
| 3 x 10, 2 traits | 200 | 1 | 83 | 4 | 77 | 95 | 98 | −.01 |
| 3 x 10, 2 traits | 200 | 3 | 79 | 1 | 46 | 95 | 98 | .05 |
| 3 x 10, 2 traits | 500 | 0 | 98 | 2 |  | 96 | 94 | −.01 |
| 3 x 10, 2 traits | 500 | 1 | 97 | 1 | 100 | 96 | 96 | .00 |
| 3 x 10, 2 traits | 500 | 3 | 95 | 6 | 96 | 96 | 95 | .00 |
| 3 x 10, 3 traits | 200 | 0 | 86 | 1 |  | 97 | 95 | .00 |
| 3 x 10, 3 traits | 200 | 1 | 79 | 1 | 39 | 95 | 95 | −.01 |
| 3 x 10, 3 traits | 200 | 3 | 83 | 5 | 53 | 90 | 94 | −.01 |
| 3 x 10, 3 traits | 500 | 0 | 100 | 2 |  | 94 | 95 | .00 |
| 3 x 10, 3 traits | 500 | 1 | 99 | 2 | 99 | 94 | 96 | .00 |
| 3 x 10, 3 traits | 500 | 3 | 93 | 1 | 95 | 94 | 97 | .00 |
| 4 x 8, 2 traits | 200 | 0 | 99 | 4 |  | 97 | 92 | .00 |
| 4 x 8, 2 traits | 200 | 1 | 100 | 4 | 52 | 92 | 96 | .00 |
| 4 x 8, 2 traits | 200 | 3 | 99 | 3 | 63 | 91 | 96 | .00 |
| 4 x 8, 2 traits | 500 | 0 | 100 | 5 |  | 95 | 96 | .00 |
| 4 x 8, 2 traits | 500 | 1 | 99 | 2 | 99 | 97 | 96 | .00 |
| 4 x 8, 2 traits | 500 | 3 | 100 | 1 | 98 | 94 | 98 | −.01 |
| 4 x 8, 3 traits | 200 | 0 | 97 | 2 |  | 98 | 96 | .01 |
| 4 x 8, 3 traits | 200 | 1 | 99 | 5 | 40 | 93 | 94 | −.02 |
| 4 x 8, 3 traits | 200 | 3 | 98 | 1 | 63 | 94 | 91 | .00 |
| 4 x 8, 3 traits | 500 | 0 | 100 | 2 |  | 95 | 97 | .00 |
| 4 x 8, 3 traits | 500 | 1 | 100 | 5 | 97 | 95 | 94 | .01 |
| 4 x 8, 3 traits | 500 | 3 | 100 | 3 | 97 | 94 | 94 | .00 |

- With 500 persons and at most one changed block, the coverage is 95.2% for the means and 95%
  for the standard deviations, and 2.4% of the pairs had a false alarm.
- With three changed blocks that of the means falls to 91.0%, and to 78% with blocks of two.
- If nothing differs, equal loadings were rejected in 1.1% of the pairs with 200 persons and
  2.4% with 500, and equal thresholds in 4.1% and 3.6%: the first test is conservative.
- **One loading 60% lower**, ten blocks of three, three traits and 1000 persons per group: found
  in the 100 pairs; false alarms in 2%, coverage of 94.3% for the means and 93.7% for the
  standard deviations.
- Starting from the solution of all the persons changed the difference in the first trait by
  more than .001 in 6 of 2848 pairs, at most by .003. It made 7 more pairs usable and 2 fewer.

## What this shows

The example was simulated with the same model that is fitted, so this shows that
the estimation works, not that the model suits real questionnaires.
