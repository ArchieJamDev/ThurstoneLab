# ThurstoneLab 1.2.0 (2026-12-27)

Checked answers, more honest errors, limits of size and a report that follows what the
jamovi team has asked of the other modules of the suite.

* **Ranks are checked.** A rank must be a whole number from 1 to the size of the block. Any
  other value (0, 99, 1.5, a 7 in a block of three or a text) was read as an order; now it is
  impossible, as in the other formats: the row gives no comparison in that block. The table
  of blocks gives the count of each column, and the R code of the report does the same.
  **Results change if the data had such values**, also with ranks of the whole questionnaire
  (1 to 30): they must be turned into ranks within each block. A row of ratings that happen
  to be 1, 2 and 3 still cannot be told from a valid order.
* **One way of declaring the design at a time.** With the boxes, the panel hides the text and
  the columns of the answers; with the text, it hides the boxes and the list of blocks. What
  was written in the other way is kept.
* **Generate blocks in order asks first** if it would replace blocks edited by hand or saved
  in the file.
* **A statement in two lists is named in the panel** as soon as it is declared, also in the
  design as text.
* With one statement per trait in turn, a forgotten statement cannot be given a place. The
  panel now names the columns that look like one.
* **Comparing three or more groups** no longer stops when one of them cannot be compared,
  for example because it has fewer than 200 persons.
* A single block can be deleted from the list of blocks: its button was hidden with blocks
  of two or three, and stopped with an error of jamovi.
* The methods paragraph names only the groups that were compared, not all of them.
* **Unknown comparisons: honest errors.** The completions of most/least and single choice
  form one chain and are not independent, but their errors were computed as if they were.
  Now the module measures the autocorrelation, uses the number of independent completions
  that the chain is worth, and goes on up to 600 completions if it is small. The report says
  that number, the limits within which the parameters are kept and how often they were reached,
  and that the errors of the scores do not include the imputation. The errors of a single
  choice change a little, and it can take up to twice as long.
* **Comparison between groups.** With three or more groups, Holm's adjustment covers all the
  pairs, so p values are higher than before. A unique variance is kept above zero in a group
  only under the conditions of the main analysis, and always with a warning. The methods
  paragraph says what each group takes from the solution of all the persons.
* If the comparison of a group fails, the notice gives the message of R.
* **Limits of size.** The model is estimated up to 90 comparisons, or 60 when the answers
  leave comparisons unknown; groups are compared while the comparisons of the design
  multiplied by the groups do not pass 300; and scores are given for up to 20,000 persons.
  Above a limit a notice says so and everything else is shown, instead of a wait of hours.
  **An analysis above them that used to be estimated no longer is.**
* **The imputation and the search for blocks that work differently can be stopped** at any
  completion and at any block, by changing an option or deleting the analysis.
* The module is compiled for macOS and Linux too, and tested on the three systems with the
  R and the packages of jamovi 28.21.
* The table and the key findings of the simulation give the same margin for the percentage
  of usable solutions.
* The R code, the syntax for Mplus and the lines of the design are preformatted results
  (*R code*, *Mplus syntax*, *Lines of the design*), apart from the text that explains
  them. The line of R that writes the data for Mplus is now a comment of the syntax, so the
  whole block can be saved as `model.inp`.
* **The explanations are text results**, without HTML or styles of their own, so jamovi
  gives them its font, width and theme. The names of the statements are shown as they are,
  whatever characters they have.
* In the *Design* table every value is a number: what was in brackets, such as the
  reverse-keyed statements, has its own row, and the type of design is a note. A mean
  utility fixed to set the scale has a footnote instead of a word in the column of its error.
* The panel starts with the variables, like the other analyses of jamovi. **Blocks** is
  closed at first and opens as soon as a trait has statements.
* The list of blocks no longer adds a style sheet to the panel. Its columns are shown
  complete, as before.
* The texts with several values have named placeholders, which are easier to translate.
* The rows of *Comparison of designs* appear before the calculation starts.
* Each result declares in its `.r.yaml` file the options that show it.
* The names of the real example datasets are in Spanish too.
* **Minimum jamovi version 28.21.0** (it declared 1.0.8), the one in which it has been tested.
* Minimum versions of ThurMod (1.1.20) and lavaan (0.6-21), those of the validation.
* One licence in every file: GPL-3.0-or-later, as the headers of the code already said.
* With answers completed by multiple imputation, the references include Rubin (1987).
* **New icon and logo.** They show a forced-choice block: the statement that describes the
  person most, the one that describes them least and the one left without a mark. In the
  README the icon no longer rises above the name or falls below the tagline.

Analyses saved with 1.1.0 keep their options: none changed its name.

# ThurstoneLab 1.1.0 (2026-12-26)

Planning a questionnaire before collecting data.

* **Simulation and Sample Size**, a second analysis that needs no data. For a design,
  regular or written as text, and the loadings that you assume, it gives:
  * the **reliability** that the scores can reach, and the blocks needed for a target;
  * the **sample size**: usable solutions, error, bias and coverage in 100 simulated
    samples of each size, with a verdict under your own targets;
  * a **comparison of blocks** of two, three and four, linked or not, by the minutes
    that they take.
* Three plots, help, interpretations of your own numbers, a methods paragraph, the
  design as text for the main analysis and R code that simulates a synthetic sample.
* **Syntax for Mplus**, as text and off by default, in the main analysis. The module
  never runs Mplus.
* Scores of blocks of four are computed about three times faster, with the same result.
* The standard errors are the same with lavaan 0.6 and 0.7, which changed how it computes
  them. jamovi 28.21 has 0.6-21, so nothing changes there.

* Four **real example datasets** in the Data Library: the HEXACO-60 in blocks of three
  (Li et al., 2025), 536 to 549 persons each.

Analyses saved with 1.0.0 keep their options: none changed its name.

# ThurstoneLab 1.0.0 (2026-12-26)

All block sizes and answer formats, comparison of models and a manual.

* **Blocks of two, three and four**, the same size in the whole questionnaire.
* **Design as text**, for what the boxes cannot declare: one line per trait and one
  per block. It reads ranks, statements in order, paired comparisons, most/least
  and single choices, and **linked blocks** with one column per statement and block.
* **Unknown comparisons.** Most/least with four statements and single choice with
  three or four are completed by multiple imputation from the model.
* **Comparison of models**: latent means, unrestricted thresholds and Thurstone's
  cases II, III and V, with a rule declared beforehand. **Mean utilities** of the
  statements.
* **New results**: proportions of the choices, desirability within the blocks,
  trait correlations, residuals by comparison and block, precision, profile of a
  person, and classical scores against the Thurstonian ones.
* **Interpretations that depend on the data.** After each table, what your own numbers say
  by trait, statement, block, group and person, what they mean and what to do; at the end,
  a suggested decision with every reason found.
* **Help, the fixed text**, apart from them: what each section and plot is, how to read it
  and its common error. It is on by default; untick *Help (fixed text)* for a compact report.
* **A title for every text**: each finding, warning, point of the help and part of the
  methods text starts with a short title in bold.
* **How far apart two persons must be** to be told apart with 95% confidence, about 2.8
  standard errors, is given for each trait. The previous text asked for only one.
* **First page**: warns that the scores include the blocks that work differently between
  groups, and names the traits that are not precise enough at any score.
* **Linked blocks**: the standard errors of the scores are corrected for the error
  that a repeated statement brings to all its blocks.
* **More reliable estimation.** Several starting points avoid the local solutions
  found with real data (HEXACO-60). A unique variance slightly below zero is kept
  at 0.05, with a warning, instead of withholding every score. A solution that the
  data do not determine gives no scores, even if it fits well.
* **Faster**: about four times with the example, and the same solution.
* **Precision along the trait**: typical standard error at each score, and the scores
  that reach a reliability of .70.
* **Comparison between groups**: invariance of loadings and thresholds, blocks that
  work differently (DIF) with the size of the change, and differences in the means and
  standard deviations of the traits without those blocks. It needs 200 persons per
  group and the complete order of each block. A second example has two groups.
* **Editor with line numbers** for the design as text and for the desirability of the
  statements, and a button that writes the names of the statements.
* The list of blocks shows only the columns of the block size, and all fit in the panel.
* **Tables and plots that fit the page**: short names do not break, columns that say
  nothing are hidden, and the names in the plots do not overlap.
* The drop-downs of the blocks are filled when a saved analysis is opened.
* **Manual** in English and Spanish, in `docs/manual/`.

Analyses saved with 0.2.0 keep their options: none changed its name.

# ThurstoneLab 0.2.0 (2026-12-25)

Estimation of the Thurstonian IRT model and scores of the persons.

* **Estimate the model and the scores**, off by default. The syntax comes from
  ThurMod and lavaan estimates it with ULSMV or WLSMV. The loadings start with
  the declared direction of each statement.
* **Fit** corrected for redundant comparisons: degrees of freedom, p, CFI and
  RMSEA with its 90% interval, plus SRMR.
* **Loadings**, raw and standardized, with intervals, a plot and the statements
  to review; **trait correlations** and, optionally, **thresholds**.
* **Scores** (mode of the posterior distribution, with the likelihood of the
  whole order of each block) with standard errors and reliability. They can be
  saved to the data. Own code, because `get.scores()` of ThurMod 1.1.20 departs
  from the estimated model (see `validation/`).
* **Unusable solutions give no scores.** No convergence, missing standard errors,
  impossible variances, traits that cannot be told apart and statements clearly
  against their declared direction are named with what to check.
* **Most preferred statement**: whether 1 or 3 marks the first choice. The data
  cannot reveal a wrong coding, which reverses every score.
* Persons without a strict order in every block are left out and counted.
* **Methods paragraph**, and R code that repeats the estimation.
* New dependencies: ThurMod, lavaan and pbivnorm.

Limits: unlinked blocks of three with complete ranks.

# ThurstoneLab 0.1.0 (2026-12-25)

First version: declaration and preview of a forced-choice design. Models and scores came
in 0.2.0.

* **Thurstonian Forced-Choice**, one analysis in the **Thurstone Lab** menu.
* **Traits and direction.** One box per trait with two lists, positive and
  reverse-keyed statements, so each statement is placed only once.
* **Blocks of three.** Written by hand or with *Generate blocks in order*, by
  the order of the columns or taking the traits in turns. The drop-downs offer
  only declared statements and show the trait of each one.
  A statement that seems forgotten (its column holds the ranks 1, 2 and 3 but
  it is in no trait) keeps its place in the block and is marked, so it does not
  shift the blocks after it.
* **Check of each block.** Repeated, missing or undeclared statements are named
  in the table with what to correct; the block is left out of the preview.
* **Check of the ranks.** Rows with a strict order, with ties and incomplete,
  for each block. Ties usually mean that the block is not the administered one,
  so the block is not marked as correct and the design is not called ready.
* **Block map** and **comparison matrix**.
* **Key findings, interpretation and R code** that declares the same design for
  ThurMod. Reading guides are optional and off by default.
* Interface and report in English and Spanish.
* Simulated example dataset: 30 statements of three traits in ten blocks.

Limits: blocks of three only, and one column per statement with its rank within
the block. A statement ranked again in another block, paired comparisons and
most/least choices cannot be read yet.
