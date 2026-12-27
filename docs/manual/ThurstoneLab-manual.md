# ThurstoneLab manual

**Version 1.2.0** · [DOI 10.5281/zenodo.25695449](https://doi.org/10.5281/zenodo.25695449) · [Versión en español](ThurstoneLab-manual-es.md)

ThurstoneLab adds two analyses to jamovi, in **Thurstone Lab › Forced Choice**:
**Thurstonian Forced-Choice**, which analyzes your answers, and **Simulation and Sample
Size**, which plans a questionnaire before you have any. They are for questionnaires in
which the person ranks or chooses among the statements of a block instead of rating each
one.

1. [What it does and what it does not do](#1-what-it-does-and-what-it-does-not-do)
2. [Preparing the data](#2-preparing-the-data)
3. [Example, step by step](#3-example-step-by-step)
4. [Design as text: other formats and linked blocks](#4-design-as-text-other-formats-and-linked-blocks)
5. [Reading the results](#5-reading-the-results)
6. [Writing it up](#6-writing-it-up)
7. [Options](#7-options)
8. [Warnings and what to do](#8-warnings-and-what-to-do)
9. [Time and size](#9-time-and-size)
10. [Simulation and sample size](#10-simulation-and-sample-size)
11. [References](#11-references)

## 1. What it does and what it does not do

**It does**

- Declare and check the design: traits, direction of each statement and blocks of
  two, three or four, linked or not.
- Read ranks, statements in order, paired comparisons, most/least choices and
  single choices.
- Estimate the Thurstonian IRT model (Brown & Maydeu-Olivares, 2011), with fit
  corrected for redundant comparisons (Jansen & Schulze, 2024).
- Give each person a score and a standard error per trait, and save them.
- Show how precise the scores are along each trait, and not only on average.
- Compare groups: whether the blocks work the same in all of them (invariance and
  DIF) and how much their traits differ.
- Compare the model with others of the same family and give mean utilities.
- Plan a questionnaire with simulated persons: the reliability that a design can reach,
  the sample size and the comparison of block sizes.
- Write the model for Mplus, as text. It never runs Mplus.
- Say in plain words what the results mean and what to review.

**It does not**

- Mix blocks of different sizes in one analysis.
- Measure how desirable a statement is. It uses the values that you enter.
- Give norms or cut-off scores. The scores are relative to your sample.
- Say which statement of a block causes a difference between groups. The data only
  show that the block works differently.
- Correct the saved scores for blocks that work differently between groups.
- Replace a well-built questionnaire. With few traits and only positive
  statements, the scores may not compare persons well even if the fit is
  excellent.

## 2. Preparing the data

One row per person. The columns depend on how the blocks were answered. With
statements 1, 2 and 3 in a block, and a person who prefers 2, then 1, then 3:

| Format | Columns per block | That person |
| --- | --- | --- |
| The rank of each statement | one per statement | 2, 1, 3 |
| The statement in each place | one per statement | 2, 1, 3 |
| Paired comparisons (1–2, 1–3, 2–3) | one per pair | 0, 1, 1 (or 2, 1, 1) |
| The most and the least preferred | 2 | 2, 3 |
| Only the most preferred | 1 | 2 |

The first two formats look alike and are not the same. In the first one, column 1
holds the rank of statement 1. In the second one, it holds the number of the
statement that came first. With the order 3, 1, 2 the ranks are 2, 3, 1 and the
places are 3, 1, 2. The data do not reveal a mistake here.

- The number of a statement is its position in the block, starting at 1.
- In blocks of four, the pairs go 1–2, 1–3, 1–4, 2–3, 2–4, 3–4.
- In blocks of two, use *Only the most preferred* or *Paired comparisons*.
- A person with a missing or impossible answer in any block is left out of the
  estimation and counted.
- A rank is a whole number from 1 to the size of the block. Any other value (0, 99, 1.5, a
  text) is impossible: it is counted by column under the table of blocks and that row gives
  no comparison in the block. If ratings from 1 to 7 are used by mistake, most rows are
  marked; a row with 1, 2 and 3 in some order cannot be told from real ranks. If all the
  statements of the questionnaire were ordered at once (1 to 30, for example), compute first
  the rank of each one within its block.

**How many persons and blocks.** There is no fixed number. As a guide, the module
warns below five persons per free parameter, and needs at least two statements per
trait. Mixing positive and reverse-keyed statements in the same block helps more
than anything else to recover the level of each trait.

## 3. Example, step by step

The module includes a simulated questionnaire: 1000 persons, 30 statements, three
traits and ten blocks of three, with one reverse-keyed statement in each block.

1. Open **⋮ → Open → Data Library → Thurstone Lab** and choose the simulated
   blocks of three.
2. Open **Thurstone Lab › Forced Choice › Thurstonian Forced-Choice**.
3. In the box of each trait, put the statements of one letter (A, B or C). The
   names ending in `_r` go in **Reverse-keyed statements** and the others in
   **Positive statements**.
4. Press **Generate blocks in order**. The table of blocks must show 10 blocks,
   each with 1000 valid rows and *Correct*. The × of a row deletes that block. If you
   have changed the list by hand, the button asks before replacing it.
5. Tick **Estimate the model and the scores**. In these data 1 is the first
   choice, so leave **Most preferred statement** as it is.

![The declared example and its key findings](../screenshots/manual-en.png)

What you must see:

| Result | Value |
| --- | --- |
| Model fit | χ²(372) = 382, p = .352, CFI = .998, RMSEA = .005 [.000, .013], SRMR = .046 |
| Correlations between traits | .02 (A–B), .02 (A–C), −.04 (B–C) |
| Standardized loadings | from .42 to .89 in absolute value, each in its direction |
| Reliability of the scores | .64 (A), .66 (B), .64 (C) |

The traits were simulated without correlation, so correlations close to zero are
the right answer. A reliability near .65 is enough to describe groups and not to
decide about one person.

6. Open **Scores** in the panel and tick **Scores and standard errors** to add them
   to the data.
7. Open **Model Comparison** and tick *Mean utilities* and *No traits, equal
   variances*. The latent means model fits as well (CFI = .998) with fewer
   parameters; the model without traits fits much worse (CFI = .307), which
   supports that the traits are needed.

### Practice with real data

The data library also has four real questionnaires: the HEXACO-60 in blocks of three,
answered by 536 to 549 persons each (Li et al., 2025). They have six traits and 20 blocks.
Put in each trait box the columns with its letter (H, E, X, A, C or O), those ending in
`_r` in **Reverse-keyed statements**, press **Generate blocks in order** and estimate.
Versions 1, 3 and 4 give scores; version 2 does not, because two traits cannot be told
apart, and shows what the report says then. The fit is modest (CFI from .80 to .89), as
often happens with real answers. Columns, expected values and licence:
[`data/README.md`](../../data/README.md).

### If a statement is forgotten or repeated

- **In two lists.** The panel names the statement and its lists below the boxes. Remove it
  from one: until then only the first one counts.
- **In no list, with the blocks in column order.** A column with ranks between the declared
  ones keeps its place in its block, marked *(no trait)*, so the blocks after it do not
  shift. At the ends it is added only if it completes the last block.
- **In no list, with one statement per trait in turn.** Its place would depend on its trait,
  which is unknown, so it is not added and the blocks after it can be wrong. The panel names
  the columns that look like a forgotten statement: put it in its trait and generate again.

## 4. Design as text: other formats and linked blocks

The boxes read one column of ranks per statement. For everything else, choose **As
text (any format of answers)** in **Declare the design**. The panel then shows the editor
and the columns of the answers instead of the boxes and the list of blocks, which are kept
and come back if you return to the boxes:

```
Openness: o1, o2, -o3
Calm: c1, -c2, c3
Order: -r1, r2, r3

o1, c1, r1
o2, c2, r2
o3, c3, r3
```

- One line per trait: its name, a colon and its statements. A `-` before a
  statement marks it as reverse-keyed.
- One line per block, with its statements in the order in which they were shown.
- The names of the statements are free: they do not have to be columns.
- The results change when you click outside the editor.

Then choose the format in **Each block has** and put the columns in **Columns of
the answers**, block after block. The order of the columns is the only link between
data and design, so check the table of blocks before you go on. If the number of
columns does not fit, nothing is read and the key findings say how many are needed.

**Linked blocks.** Write the statement in each block where it appears and give one
column per statement *and* block. The same two statements cannot be together in two
blocks. Repeated statements bring the same error to several blocks; the module
corrects the standard errors of the scores for it by simulation.

**Most/least with four statements, and single choice with three or four.** These
answers leave comparisons unknown: who marks only the best does not say how the
others compare. Leaving them out would bias the results, because what is missing
depends on the answer (Brown & Maydeu-Olivares, 2012). The module completes them
from the model itself, 300 to 600 times, and pools the results. The fit is then
optimistic, and the standard errors are larger than with complete ranks. Four things to
know:

- **The completions are not independent.** Each one starts from the one before. The module
  measures how much they resemble each other and says how many independent ones they are
  worth. With most/least they are worth about a hundred or more; with a single choice,
  sometimes fewer than ten for some loading. The standard errors take it into account, but
  they are approximate.
- **The correlations between traits are less certain.** In simulations of a single choice in
  blocks of three, their 95% intervals held the true value 88 times in 100.
- **There are limits.** So that an extreme completion cannot stop the calculation, the unique
  variances stay between 0.1 and 5, the standardized loadings below .949 and the
  correlations between traits away from ±1. They act as prior information. With a single choice they are
  reached often: do not trust loadings close to .949.
- **The error of the scores does not include the imputation.** It takes the loadings and the
  other parameters as known, as with any other format.

## 5. Reading the results

| Result | Question it answers |
| --- | --- |
| Key findings | What was declared, how did it fit and what needs correcting? |
| Design, blocks and balance | Is each block right, and do its answers fit it? |
| Block map and comparison matrix | What was compared with what? |
| Choices | Is there a comparison in which almost everyone agrees? |
| Desirability | Which blocks have statements of very different desirability? |
| Model fit | Does the model reproduce the choices? |
| Comparison of models | Does another model explain them as well? |
| Trait correlations | How are the traits related, apart from the format? |
| Loadings | Does each statement measure its trait, in its direction? |
| Mean utilities | How much does each statement attract, apart from the traits? |
| Residuals | Which blocks does the model reproduce worst? |
| Scores, precision and profile | How sure are we of the score of each person? |
| Precision along the trait | At which scores does the questionnaire measure well? |
| Invariance between groups and DIF | Do the blocks work the same in every group? |
| Differences between groups in the traits | How much do the groups differ? |
| Classical and Thurstonian scores | How much does ordinary scoring distort the order and the correlations? |

### How the report is explained

The report has two kinds of text:

- **Interpretations, the text that changes with your data.** Always shown. After each
  table, the **applied interpretation** gives the result with its numbers, the detail by
  trait, statement, block, group or person, what it means, what your sample size allows
  and what to do. At the end, the **suggested decision** says which use of the scores is
  defensible, which is not yet, with every reason found, and the next steps.
- **Help, the fixed text.** The same with any data: before each table, what the result is,
  how to read it and the common error; under each plot, its objective, axes, colors,
  expected pattern, warning sign and possible decision.

Every paragraph and point starts with a title in bold that says what it is about. In the
**methods paragraph** those titles separate its parts; delete them if your article does not
need them.

Help is on at first. For a shorter report untick **Help (fixed text)** under **Report Content**.
The interpretations help to write and review; they do not replace your judgment of what
the statements say.

**Are two persons different?** One standard error is not enough to say so. With 95%
confidence their scores must be about 2.8 standard errors apart (1.96 × √2). With a
typical error of 0.60 that is 1.7 points. The interpretation of the scores gives that
distance for each trait.

**Declared desirability and choices.** The desirability you write is a judgment made
beforehand; the choices are what persons did. The report compares them: in an unbalanced
block the most desirable statement may not be the preferred one. Review such a block in a
new pilot; on its own it does not prove that desirability moved the choices.

Classical scores count the points that each trait wins in its blocks, and their
correlations depend on how the blocks were built. If all the statements go in the same
direction, what one trait wins another loses: the correlations are pushed down and the
scores only describe the order of the traits within a person. In a comparison between a
positive and a reverse-keyed statement both traits win the point or neither does, which
pushes the correlations up. That is why, in the example, the classical correlations are
0.28 to 0.40, although the traits were simulated without correlation.

### Precision along the trait

A single reliability hides that a questionnaire can measure some persons better than
others. The table gives the typical standard error of the persons with a score of −2,
−1, 0, 1 and 2, and the scores that reach a reliability of .70. The plot draws the whole
line. If you will use a cut-off point, look at the error there. The line describes the
questionnaire with the estimated parameters: it does not include the error of
estimating them.

### Comparison between groups

Put a nominal variable, such as sex or country, in **Groups to compare**. Its first
level is the reference and the others are compared with it. Read the results in this
order:

1. **Groups compared.** The model must be usable in each group on its own.
2. **Invariance between groups.** Tests whether the loadings, and then the thresholds,
   are equal. It allows for different means and standard deviations of the traits.
3. **Blocks that work differently (DIF).** Which blocks are the reason, and how much
   the choices change in persons with the same traits. A change of 0.10 is 10 more
   persons in 100 with the same choice.
4. **Differences between groups in the traits.** Means and standard deviations, without
   the blocks that work differently. The last column gives the difference with every
   block, to see how much those blocks matter.

To try it, open the second example of the data library, *Simulated forced-choice blocks
in two groups*, declare it as in section 3 and put `group` in **Groups to compare**. Only
block 5 must appear for review, in the thresholds. The mean of trait A is 0.58 higher in
group B; with block 5 included it would be 0.72.

![Blocks that work differently in the example of two groups](../screenshots/groups-en.png)

**How far it can be trusted**

- At least 200 persons per group are required, and 500 or more are advisable. With 250
  persons per group and 30 statements, 1 comparison in 4 was not possible; with 270 and
  60 statements, half of them were not.
- In simulations of five designs, with blocks of two, three and four, 3 comparisons in 100
  flagged by mistake some block that worked the same (4 with 200 persons per group). With
  500 persons per group, one block whose statement had moved 0.5 was found 97 times in 100;
  with 200, only 46.
  Changes in a loading are harder to see: one that fell by 60% was found 87 times in 100
  with 1000 persons per group.
  Smaller changes, or smaller groups, are missed more often: finding nothing does not
  prove that the groups are equal.
- The traits of two groups are only comparable if most blocks work the same. If several
  change in the same direction, the differences in the traits are biased. With three
  changed blocks the 95% intervals of the means held the true value 92 times in 100, and only
  78 with blocks of two, where half of those blocks were not found. If half or
  more are flagged, the module warns against comparing the means.
- With three or more groups, the p values of the blocks are adjusted for all the pairs. Those
  of the tests of equality and of the means are not, and a note says so.
- It needs the complete order of each block. With most/least in blocks of four, or a
  single choice in blocks of three or four, the groups are not compared.
- The saved scores take every block as equal. If a block works differently, do not
  compare persons of different groups with them.

## 6. Writing it up

The module writes the methods paragraph with your numbers. For the example, a
complete report could be:

> 1000 persons ranked 30 statements of three traits in ten blocks of three; ten
> statements were reverse-keyed. The ranks were recoded as 30 paired comparisons and
> a Thurstonian IRT model (Brown & Maydeu-Olivares, 2011) was estimated with ULSMV in
> lavaan (Rosseel, 2012), with syntax from ThurMod (Jansen, 2026). With degrees of
> freedom corrected for redundant comparisons (Jansen & Schulze, 2024), the fit was
> χ²(372) = 381.78, p = .352, CFI = .998, RMSEA = .005, 90% CI [.000, .013],
> SRMR = .046. Standardized loadings were between .42 and .89 in absolute value. The
> scores were the mode of the posterior distribution, and their empirical
> reliability was .64, .66 and .64.

Give also the sample, how the blocks were built and balanced, and which statements
you reviewed. If comparisons were completed by imputation, say so: the methods
paragraph includes it.

## 7. Options

| Option | Default | What it does |
| --- | --- | --- |
| Declare the design | With boxes | Boxes or text |
| Statements per block | 3 | 2, 3 or 4, the same in all the blocks |
| Each block has | Ranks | Format of the answers (design as text) |
| Order | Column order | How *Generate blocks in order* forms the blocks |
| Estimate the model and the scores | Off | Runs the model |
| Most preferred statement | Lowest number | Whether 1 or the highest rank is the first choice |
| Estimator | ULSMV | ULSMV or WLSMV |
| Confidence level | 95% | Of all the intervals except that of the RMSEA (90%) |
| Trait correlations plot, loadings plot | On | Plots of the model |
| Thresholds, residuals | Off | Extra detail of the model |
| Model Comparison | Off | Latent means, unrestricted thresholds and Thurstone's cases II, III and V |
| Distribution, classical scores | On | Plots of the scores |
| Precision, correlations contrast, profile of a row | Off | Extra plots of the scores |
| Precision along the trait | On | Table and plot of the error at each score |
| Groups to compare | Empty | Nominal variable; the first level is the reference |
| Plots of the differences in the traits and by comparison | On | Plots of the comparison between groups |
| Scores and standard errors; classical scores | Off | Add columns to the data |
| Desirability of the statements | Empty | One line per statement, as `name: value` |
| Largest acceptable range | 1 | From which a block is called unbalanced |
| Help (fixed text) | On | Text that explains each section and plot and does not change with the data |
| Key findings summary, balance of the statements, block map, comparison matrix, proportions of the choices | On | Sections of the report about the design |
| Methods paragraph, equivalent R code | On | Text to report and repeat the analysis |
| Syntax for Mplus (text only) | Off | The same model as an Mplus input file, once it has been estimated here. Its first line, a comment, has the R code that writes the data |

The model without traits with free covariances (case II) is estimated only with
linked blocks and up to 15 statements. Those of cases II and III are not identified
with blocks of two.

**What the desirability is.** It says how good each statement sounds to anyone,
whatever trait it measures. It does not come from your data: a few judges rate each
statement, for example from 1 (it sounds very bad) to 5 (it sounds very good), and you
write the mean of each one. If one statement of a block sounds much better than the
others, many people choose it for that reason. It is optional: without it nothing else
changes, and with it neither the model nor the scores do. It only marks the blocks to
review. In **Desirability**, press **List the statements** to write all the names, and
type each number after its colon. The results change when you click outside the editor.

## 8. Warnings and what to do

| Warning | What to do |
| --- | --- |
| Blocks with ties | The statements were probably not ranked together. Check the blocks |
| Impossible values | Check the format and the order of the columns |
| Circular answers | A was preferred to B, B to C and C to A. Those persons are left out |
| The data do not determine these traits | Add persons, blocks or reverse-keyed statements. No scores are given |
| Correlations too close to 1 or −1 | The design cannot tell the traits apart. No scores are given |
| Statements clearly against their direction | Check whether they are in the right list, and the coding of the ranks |
| Unique variance kept at 0.05 | The estimate fell below zero, or so close to it that the loading was almost 1, and sampling error can explain it. Look at that statement with care. The warning says whether it was in all the persons or in one group; there, a difference in that variance cannot be seen |
| Fewer than five persons per parameter | Read the results as provisional |
| A group with fewer than 200 persons, or whose solution cannot be used | That group is not compared. Join categories, if it makes sense, or add persons |
| The design has more comparisons than the module estimates | Up to 90, or 60 when the answers leave comparisons unknown. Estimate a part of the blocks that has every trait, or the whole design in R |
| Too many groups for the design | The comparisons of the design multiplied by the groups cannot pass 300: with 30 comparisons, 10 groups; with 60, 5; with 90, 3. Join categories or filter |
| More than 20,000 persons | The model is estimated without scores. Filter the data in parts to get them; each part has its own scale |
| Groups with fewer than 500 persons | Only large differences are found. Do not read their absence as proof |
| The scores include blocks that work differently between groups | Do not compare persons of different groups with them. For the means use the table of differences, which leaves those blocks out |
| Traits that reach a reliability of .70 at no score | Do not decide on single persons in them. Add blocks that inform about those traits |
| Unequal declared desirability | Review those blocks in a new pilot. It does not prove that desirability moved the choices |
| Half or more of the blocks work differently | Do not compare the means of those groups |

**Two mistakes that no warning can detect.** If the highest rank is the first choice
and you do not say so, the fit is the same and every score comes out reversed. And
if ranks are declared as places, or the other way round, the results are wrong
without any sign.

## 9. Time and size

Measured on 25 December 2026 on a Linux server with jamovi 28.21, one core per
analysis. On a Windows laptop the first design took 43 s: an ordinary computer can
take about four times as long.

| Design | Persons | Time |
| --- | --- | --- |
| 10 blocks of three, complete ranks | 1000 | 12 s |
| The same, plus two models to compare | 1000 | 20 s |
| 20 blocks of three, six traits, complete ranks (real data) | 540 | 18 to 27 s |
| 6 blocks of four, most/least | 1000 | 35 to 55 s |
| 10 blocks of three or 6 of four, single choice | 1000 | 35 to 80 s |
| 10 blocks of three, two groups of 600 | 1200 | 11 s |
| 20 blocks of three, six traits, two groups of 270 (real data) | 540 | 1 to 3.5 min |

The time grows fast with the size of the questionnaire. Measured on 27 December 2026 with
simulated answers of 1000 persons, on a similar server; the longer times are those of an R
without a fast matrix library:

| Comparisons | Complete ranks | Single choice |
| --- | --- | --- |
| 30 | 4 s | 1.5 min |
| 60 | 17 to 27 s | 7.5 min |
| 90 | 1 to 5 min | Not estimated |

To stop an analysis that is running, change an option or delete it. With unknown comparisons
and between groups it stops in a few seconds, or, if a model is being estimated at that
moment, when it ends.

After that, showing or hiding a result does not estimate again, except in a saved file
that was opened again. The Windows module
(`.jmo`) weighs about 0.95 MB.

**What has been checked.** Loadings, correlations and fit equal those of ThurMod
and lavaan with blocks of two, three and four, linked or not. With simulated data
the 95% intervals of the scores hold the true value about 95 times in 100, and
about 94 when unknown comparisons had to be completed. With the public responses of 2166 persons to four versions
of a HEXACO-60 questionnaire in blocks of three (Li et al., 2025), the module gave
scores in three. In the fourth it withheld them, because two traits could not be told
apart. The comparison between groups gives the same differences as a joint model in
lavaan, but it has only been tried with simulated groups and with random halves of real
data, not with real groups that differ. The details are in [`validation/`](../../validation/README.md).

## 10. Simulation and sample size

**Thurstone Lab › Forced Choice › Simulation and Sample Size** needs no data. You declare
a design and the values that you assume, and it simulates persons who follow the model.
It answers three questions:

1. **What reliability can this design reach?** It appears at once. It depends on the
   blocks, the loadings and the directions, and more persons will not raise it.
2. **How many persons do I need?** Tick **Simulate samples**. For each size it simulates
   100 samples, estimates them as the main analysis does and says whether the size is
   enough.
3. **Blocks of two, three or four?** Tick **Compare blocks of two, three and four**. It
   compares the same number of statements in each size, linked or not, by the minutes
   that they take.

![The panel and the reachable reliability (jamovi in Spanish)](../screenshots/simulation-panel.png)

![Results by sample size](../screenshots/simulation-sample-size.png)

![Comparison of designs](../screenshots/simulation-designs.png)

**The design.** *Regular* builds it from the number of traits, blocks and reverse-keyed
statements, with the traits balanced. *As text* reads yours, written as in
[section 4](#4-design-as-text-other-formats-and-linked-blocks). A regular design is also
given as text, to paste it in the main analysis when you have the answers.

**The assumed values decide the result.** Take the loadings from a pilot or from a
similar questionnaire, and repeat the plan with lower ones. The largest distance from the
average attractiveness says how unequal the statements are: with 0 all are equally
attractive, and with 1, the default, the mean utilities go from -1 to 1.

**When a size is enough.** Three conditions, and the first two are yours: at least 95% of
the samples give a usable solution, the typical error of loadings and correlations is 0.10
or less, and the 95% intervals of the loadings hold the true value between 91% and 98% of
the time (Muthén & Muthén, 2002). *Borderline* means that the simulated samples are too few
to tell: raise **Samples of each size**.

With the default values (30 statements of three traits in ten blocks of three, loadings
from 0.45 to 0.85) the average reliability is .74, 200 persons are not enough and 400 are.

| Option | Default | What it does |
| --- | --- | --- |
| Traits, blocks, reverse-keyed statements, extra blocks | 3, 10, 33%, 0 | Regular design |
| Lowest and highest standardized loading | 0.45 and 0.85 | Assumed loadings, spread between both |
| Correlation between traits | 0 | The same for every pair |
| Reliability wanted | 0.70 | Target of the design |
| Sample sizes to try | 200, 400, 800 | Up to six, from 50 to 5000 |
| Samples of each size | 100 | With fewer, the result is less certain |
| Usable solutions wanted; largest typical error | 95%; 0.10 | Targets of the sample size |
| Seed | 2026 | The same seed gives the same result |
| Seconds per block of two, three and four | 10, 17, 26 | Time to answer. They are assumptions, not data from a study: write those of your pilot |

**What to expect.** These patterns came out in the simulations made to build it:

- With reverse-keyed statements mixed in the blocks and 300 persons or more, the loadings
  come out without bias. With 150 persons many samples gave no usable solution.
- With only positive statements the correlations between traits come out biased even with
  1000 persons, the reliability is lower and each added block helps less.
- With few persons the analysis reports a higher reliability than the real one.

**What it cannot say**

- Nothing about validity. The simulated persons follow the model by construction, and
  real persons may answer carelessly or by desirability.
- Nothing about incomplete formats (most/least with four, single choice), missing answers
  or groups. It assumes complete ranks, so those designs need more persons.
- The synthetic persons are not saved in jamovi. The equivalent R code writes a file with
  a sample like them.
- Designs of more than 120 comparisons (40 blocks of three, 20 of four) are not simulated, because they would take too
  long.

**Time.** The three default sizes and the comparison took 40 s on the Linux server; count
on two or three minutes on an ordinary computer. It grows quickly with the design: each
size of 100 samples took about one minute on the server with 60 statements in blocks of
three, and from two to eleven minutes with 120. Few persons take the longest, and a size is
stopped early when less than half of its solutions can be usable. Each size appears as soon as it is ready, and
changing a target does not simulate again.

## 11. References

Asparouhov, T., & Muthén, B. (2010). *Simple second order chi-square correction* [Mplus Technical Appendix]. https://www.statmodel.com/download/WLSMV_new_chi21.pdf

Brown, A., & Maydeu-Olivares, A. (2011). Item response modeling of forced-choice questionnaires. *Educational and Psychological Measurement, 71*(3), 460–502. https://doi.org/10.1177/0013164410375112

Brown, A., & Maydeu-Olivares, A. (2012). Fitting a Thurstonian IRT model to forced-choice data using Mplus. *Behavior Research Methods, 44*(4), 1135–1147. https://doi.org/10.3758/s13428-012-0217-x

Frick, S. (2023). Estimating and using block information in the Thurstonian IRT model. *Psychometrika, 88*(4), 1556–1589. https://doi.org/10.1007/s11336-023-09931-8

Jansen, M. T. *ThurMod: Thurstonian CFA and Thurstonian IRT modeling* (Version 1.1.20) [R package]. https://CRAN.R-project.org/package=ThurMod

Jansen, M. T., & Schulze, R. (2024). Linear factor analytic Thurstonian forced-choice models: Current status and issues. *Educational and Psychological Measurement, 84*(4), 660–690. https://doi.org/10.1177/00131644231205011

Lee, P., Joo, S.-H., & Stark, S. (2021). Detecting DIF in multidimensional forced choice measures using the Thurstonian item response theory model. *Organizational Research Methods, 24*(4), 739–771. https://doi.org/10.1177/1094428120959822

Li, M., Zhang, B., Li, L., Sun, T., & Brown, A. (2025). Mixed-keying or desirability-matching in the construction of forced-choice measures? *Organizational Research Methods, 28*(2), 296–329. https://doi.org/10.1177/10944281241229784

Muthén, L. K., & Muthén, B. O. (2002). How to use a Monte Carlo study to decide on sample size and determine power. *Structural Equation Modeling, 9*(4), 599–620. https://doi.org/10.1207/S15328007SEM0904_8

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36. https://doi.org/10.18637/jss.v048.i02

The full list is in [docs/Bibliography.md](../Bibliography.md).
