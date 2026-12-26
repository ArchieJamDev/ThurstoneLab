# -----------------------------------------------------------------------------
# ThurstoneLab
# A jamovi module for Thurstonian forced-choice measurement and evidence-based
# methodological decision support on block design.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of ThurstoneLab.
#
# ThurstoneLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# ThurstoneLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with ThurstoneLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Help: the fixed text of the report.
# ES: Ayudas: el texto fijo del informe.
#
# Everything here is true for any data, and one option (showGuides, "Help")
# shows or hides all of it. It is apart from texts.R so that it can move whole
# to the help panel of jamovi when there is one. A sentence that needs a value of
# this run, or that is only true for some results, belongs in texts.R.
# ES: Todo lo de aquí vale para cualquier dato, y una sola opción (showGuides,
# «Ayudas») lo muestra o lo oculta entero. Está aparte de texts.R para poder
# llevarlo completo al panel de ayuda de jamovi cuando exista. Una oración que
# necesita un valor de esta ejecución, o que solo es cierta con algunos
# resultados, va en texts.R.
#
# guide - before a table, each sentence with the name of its title, a key of the
#   section "label" of texts.R; plot - under a plot, seven points in the order of
#   .tl_plot_help(); error - the common error of either, "" if there is none.
# ES: guide - antes de una tabla, cada texto con el nombre de su título, una clave
#   de la sección "label" de texts.R; plot - bajo un gráfico, siete puntos en el orden
#   de .tl_plot_help(); error - el error común de cualquiera, "" si no hay.
# -----------------------------------------------------------------------------

.tl_help_text <- function(self, section, key) {
    value <- switch(section,
        guide = switch(key,
            design = c(
                what = .("The design decides what the scores can say. The model only sees the comparisons between the statements of each block, never a rating of each statement."),
                linking = .("Linked blocks share statements, so comparisons of different blocks inform the same parameters. Unlinked blocks can also be scored with the Thurstonian IRT model; linking adds information, it is not a condition for scores that compare persons."),
                direction = .("A comparison of opposite direction joins a positive and a reverse-keyed statement and informs about the level of the traits. One of the same direction informs mainly about the difference between the two traits."),
                evidence = .("Unlinked blocks can give scores that compare persons (Brown & Maydeu-Olivares, 2011). What helps most to recover the level of the traits, and not only the differences between them, is the comparisons of opposite direction. Their cost is that a reverse-keyed statement next to positive ones is easier to recognize as undesirable (Bürkner et al., 2019; Jansen & Schulze, 2024; see References).")),
            desirability = c(
                what = .("Desirability is how good it sounds to agree with a statement. If the statements of a block differ much in it, persons who want to look good can choose the one that sounds best."),
                read = .("The declared values are a judgment made before the answers; the choices show what persons did. They are two different things, so compare them."),
                limits = .("An unbalanced block is a block to review, not proof that desirability moved the choices.")),
            choices = c(
                read = .("Each row gives the proportion of persons who prefer the first statement. Near .50 the persons are divided; near 0 or 1 almost everyone chooses the same."),
                care = .("A comparison tells persons apart only if they answer it differently, so the extreme ones add little to the scores."),
                limits = .("The proportion mixes how attractive each statement is with the traits of the persons. It does not say which statement measures better: the loadings do.")),
            fit = c(
                what = .("Fit asks whether the model reproduces the choices, that is, whether the comparisons relate to each other as the declared traits predict. A CFI near 1 and an RMSEA and an SRMR near 0 are better."),
                corrected = .("The degrees of freedom, p, CFI and RMSEA are corrected because ranking three or more statements makes some comparisons redundant. The SRMR needs no correction."),
                limits = .("Fit says whether the declared structure is credible. It does not say how precise the scores are."),
                reference = .("With large samples p also marks mismatches of no importance; with small ones it can miss real ones. CFI of .95 or more and RMSEA of .06 or less are rough guidelines (Hu & Bentler, 1999).")),
            models = c(
                what = .("These models put more or fewer conditions on the same choices. Comparing them shows which conditions the data accept."),
                each_model = .("Latent means (lmean) describes the thresholds with one mean utility per statement. Thurstone's cases II, III and V leave out the traits: if they fit much worse, the traits are needed to explain the choices.")),
            correlations = c(
                what = .("These are the correlations between the traits themselves, estimated by the model without the error of the scores."),
                care = .("In forced choice the answers are relative, so these correlations are hard to estimate with few traits or few comparisons of opposite direction. Read the interval before the value."),
                read = .("Values near 1 or -1 mean that the questionnaire hardly tells the two traits apart.")),
            loadings = c(
                what = .("The standardized loading says how strongly a statement depends on its trait, from -1 to 1. Its square is the part of the differences between persons in the appeal of the statement that comes from the trait."),
                direction = .("Positive statements should have positive loadings and reverse-keyed statements negative ones. A sign against the declared direction must be explained before using the scores."),
                reference = .("A loading below .30, a rough guideline, or an interval that includes zero marks a statement that says little about its trait in this format.")),
            utilities = c(
                what = .("The mean utility is how much a statement attracts choices apart from the traits of the person. It is not a measure of quality."),
                read = .("A large distance within a block means that one statement tends to win whatever the traits, for example because it sounds better or describes something common.")),
            thresholds = c(
                read = .("The threshold says what a person with average traits tends to prefer: the first statement if it is below 0, the second if it is above 0, and neither if it is near 0."),
                limits = .("The model needs the thresholds to compute the scores, but they do not say how well a statement measures: the loadings do.")),
            scores = c(
                what = .("Each score places a person in a trait. In the model the mean of each trait is 0 and its standard deviation 1, and the scores are pulled toward 0 when a person's answers give little information."),
                precision = .("The standard error (SE) is the uncertainty of a score; the typical SE is the root mean square of those of all the persons. Reliability is the part of the variance that is not error: near 1 is precise, and below about .70 it is seldom enough to report single persons."),
                limits = .("The scores are relative to this sample. The module gives no norms or cut-off points.")),
            precision = c(
                what = .("A single reliability hides that a questionnaire can measure some persons better than others. This table gives the standard error at several scores."),
                care = .("What matters is the precision where decisions are made. If you are going to use a cut-off point, look at the error there."),
                improve = .("To gain precision at one end, add blocks whose choices are still in doubt for persons at that end, and check in a new pilot whether the error falls there.")),
            groups = c(
                what = .("To compare groups, the blocks must work in the same way in all of them: persons with the same traits should have the same probability of each choice. This is called invariance."),
                order = .("Read the results in this order: the fit in each group, the tests of equality, the blocks that work differently (DIF) and, last, the differences in the traits."),
                limits = .("A block that works differently does not show a difference in the trait. It shows that something else, such as the wording, changes the choice in one of the groups.")),
            plan_reach = c(
                what = .("Reliability here is the squared correlation between the scores and the true traits, which only a simulation can know. It is computed with the assumed values, as if the statements were already calibrated."),
                design = .("It depends on the design (number of blocks, loadings and directions), not on the number of persons."),
                assumed = .("The assumed values decide the result. Take them from a pilot or from similar questionnaires, and repeat the plan with worse ones.")),
            plan_sizes = c(
                what = .("For each sample size, many samples are simulated and estimated with the same model and the same checks as in the main analysis. The question is what would happen if the study were repeated."),
                usable = .("Usable is the percentage of samples whose solution would give scores. The note under the table gives its uncertainty, because the number of simulated samples is limited."),
                spread = .("The typical error is the distance between an estimate and the assumed value. Coverage is how often the 95% intervals contain that value; it should be near 0.95."),
                reliability = .("Real is the reliability of the scores when the parameters are estimated in the same sample; reported is what the analysis would show. With few persons it promises more than it gives.")),
            plan_recovery = c(
                bias = .("Bias is the part of the error that does not go away by repeating the study: positive, the loadings come out too large; negative, too small. It is a percentage of the assumed loadings."),
                spread = .("The typical error includes the bias and the change from one sample to another.")),
            plan_designs = c(
                what = .("The same number of statements can be grouped in several ways. Larger blocks give more comparisons with the same statements, but each block takes longer to answer."),
                time = .("The minutes to the target reliability assume that adding similar blocks makes the reliability grow as the Spearman-Brown formula says."),
                linking = .("Linked designs repeat statements in extra blocks: they add time and comparisons, but no new content."))),
        error = switch(key,
            plan_reach = .("Taking this reliability as that of the future questionnaire. It is the one it would have if the assumed values were true."),
            plan_sizes = .("Looking for one magic number of persons. The size that is enough changes with the design, the assumed values and the error that is accepted."),
            plan_recovery = .("Taking a good recovery as proof that the questionnaire is valid. The simulated persons follow the model by construction."),
            plan_designs = .("Choosing a design by a difference of a few hundredths, or without having timed the blocks."),
            design = .("Adding blocks only to link them all when a trait is measured with much error. Extra linking blocks are a design option, not a proven remedy: what a trait measured poorly needs is blocks that inform about it."),
            desirability = .("Calling a block biased only because of its range, or clean only because the most desirable statement does not win. Some persons can answer to look good even if most do not."),
            choices = .("Taking a proportion far from .50 as a fault. It is one only when almost nobody chooses the other statement."),
            fit = .("Believing that a good fit guarantees precise scores, or removing blocks until the fit improves. Each change needs a reason in the content of the statements and a new sample that confirms it."),
            models = .("Choosing a model because its CFI is a few thousandths higher. A difference smaller than the declared rule does not separate two models."),
            correlations = .("Computing these correlations from the scores in the data. The scores carry error and are pulled toward 0, so their correlations are not those of the traits."),
            loadings = .("Removing a statement only because it has the lowest loading. Its whole block changes with it, and so do the comparisons of the other statements."),
            utilities = .("Comparing utilities of different scales: each scale has its own zero."),
            thresholds = .("Taking a threshold far from 0 as a fault. It only says that one statement attracts more; it is a problem when almost everyone chooses the same one."),
            scores = .("Ranking persons by differences of tenths, or taking one standard error as enough to separate two of them. It takes about 2.8."),
            precision = .("Justifying a cut-off point with the average reliability, without looking at the error at that point."),
            groups = .("Rejecting the whole questionnaire because a test of equality is significant, blaming one statement when the data only point to the block, or taking the absence of marked blocks as proof that they work the same. For the means, use the table of differences and not the scores in the data, which take every block as equal in all the groups."),
            block_residuals = .("Changing the block with the longest bar only because it is the longest. There is always one; its size says whether it matters."),
            classical = .("Using the classical scores because they order the persons almost like those of the model. They come without a standard error, and their correlations are partly a product of the design."),
            ""),
        plot = switch(key,
            map = c(
                .("see which statements form each block and which traits it compares."),
                .("none; the position has no meaning."),
                .("none; the position has no meaning."),
                .("each number is a block, joined to its statements; the color is the trait and a triangle, a reverse-keyed statement. No statement joins two blocks."),
                .("blocks that match the questionnaire that was administered, with different colors in each one."),
                .("a block with statements that were not presented together, or with a single color."),
                .("correct the list of blocks before reading anything else.")),
            map_linked = c(
                .("see which statements form each block and which ones link blocks."),
                .("none; the position has no meaning."),
                .("none; the position has no meaning."),
                .("each number is a block, joined to its statements; the color is the trait and a triangle, a reverse-keyed statement. Dark lines: a statement that appears in several blocks and links them."),
                .("blocks that match the questionnaire that was administered, with different colors in each one."),
                .("a block with statements that were not presented together, or a block that should be linked and is loose."),
                .("correct the list of blocks before reading anything else.")),
            matrix = c(
                .("see which statements are compared with each other and which never are."),
                .("statements, ordered by trait; the lines separate the traits."),
                .("the same statements."),
                .("a colored cell is a comparison (a number says in how many blocks, if more than one); white, never compared; grey, a statement with itself."),
                .("colored cells spread over every pair of traits."),
                .("two traits with no colored cell between them: they are never compared."),
                .("form some block that joins the traits that are never compared.")),
            choices = c(
                .("find the comparisons in which almost everyone chooses the same."),
                .("proportion of persons who prefer the first statement."),
                .("comparisons, named block: first > second statement."),
                .("dashed lines: 0.05 and 0.95."),
                .("bars on both sides of 0.50 and within the dashed lines."),
                .("a bar beyond a dashed line: the comparison says little about the traits."),
                .("reword one of the two statements or move it to another block.")),
            desirability = c(
                .("see in which blocks some statements sound much better than others."),
                .("declared desirability, with the values you entered."),
                .("blocks."),
                .("each point is a statement, with the color of its trait, and the band goes from the lowest to the highest value of its block; dark band, a block above the range you accept."),
                .("narrow bands: statements that sound equally good."),
                .("a wide, dark band."),
                .("compare it with the choices of that block, and review it in a new pilot.")),
            correlations = c(
                .("see at a glance which traits go together and which are opposed."),
                .("traits."),
                .("traits."),
                .("the stronger the color, the further from 0; the two colors are the two signs. Grey: a trait with itself."),
                .("values that agree with the theory of the traits, and none near 1 or -1."),
                .("a value near 1 or -1: the two traits are hardly told apart."),
                .("read the interval in the table before interpreting a color.")),
            loadings = c(
                .("see whether each statement measures its trait and in the declared direction."),
                .("standardized loading, with its interval."),
                .("statements, grouped by trait."),
                .("the shape of the point is the declared direction."),
                .("positive statements right of zero, reverse-keyed ones left, and short lines."),
                .("a line that crosses zero, or a point on the opposite side."),
                .("check the declared direction; if it is right, reword the statement.")),
            utilities = c(
                .("see which statements attract more choices whatever the traits."),
                .("mean utility, with its interval; further right, more attractive."),
                .("statements, grouped by scale."),
                .("empty circle: the first statement of each scale, fixed at 0. The color is the trait."),
                .("points close together within each scale."),
                .("a point far from the others of its scale: it tends to win or to lose always."),
                .("balance the block with statements as attractive as each other.")),
            residuals = c(
                .("see whether the model reproduces how the comparisons relate to each other."),
                .("correlation expected by the model."),
                .("observed correlation."),
                .("each point is a pair of comparisons; the names mark the largest differences, up to three, if they are above 0.10."),
                .("points close to the diagonal line."),
                .("points far from the line, above all if several share a block."),
                .("review the statements of the named comparisons.")),
            block_residuals = c(
                .("find the blocks that the model reproduces worst."),
                .("typical difference between the observed and expected correlations of the block."),
                .("blocks, from the largest to the smallest difference."),
                .("dashed line: 0.10, a rough guideline."),
                .("all the bars short and similar."),
                .("a bar beyond the dashed line, or much longer than the others."),
                .("review that block first.")),
            scores = c(
                .("see how the persons are spread in each trait and how large the error is next to that spread."),
                .("score; 0 is the mean of the trait in the model."),
                .("number of persons."),
                .("shaded band: one typical standard error to each side of the mean."),
                .("a wide distribution next to a narrow band."),
                .("a band almost as wide as the distribution: the scores hardly tell the persons apart."),
                .("add blocks for that trait, or use its scores only for groups.")),
            precision = c(
                .("compare how precisely each trait is measured."),
                .("reliability of the scores, from 0 to 1."),
                .("traits."),
                .("inside each bar, its typical standard error (SE); dashed line: 0.70, a rough guideline."),
                .("bars beyond the dashed line."),
                .("a bar that does not reach it: a score is rarely enough for decisions on single persons."),
                .("add blocks that inform about that trait.")),
            curve = c(
                .("see at which scores the questionnaire measures best and worst."),
                .("score, between the lowest and the highest of this sample."),
                .("typical standard error of the persons with that score."),
                .("one line per trait; dashed line: a reliability of 0.70, a rough guideline."),
                .("lines below the dashed one at the scores that matter for the intended use."),
                .("a line above the dashed one where a cut-off point will be placed."),
                .("move the cut-off point or add blocks that inform there.")),
            impact = c(
                .("see in which traits the groups differ and by how much."),
                .("difference in means, in standard deviations of the reference group, with its interval."),
                .("traits."),
                .("the blocks that work differently are not used."),
                .("short intervals; which side they are on depends on the question of the study."),
                .("a line that crosses zero: the difference is not clear."),
                .("report the difference with its interval, not only whether it is significant.")),
            dif = c(
                .("find the comparisons that work differently between the groups."),
                .("change in the probability of preferring the first statement, from the reference to the other group, in persons with the same traits."),
                .("comparisons, named block: first > second statement."),
                .("a triangle marks the blocks with a clear difference."),
                .("points close to zero."),
                .("a triangle far from zero."),
                .("review the statements of that block before comparing persons of different groups.")),
            classical = c(
                .("see how much the order of the persons changes from one score to the other."),
                .("classical score: points won in the blocks."),
                .("Thurstonian score."),
                .("each point is a person; r is the correlation between the two scores."),
                .("points close to the line."),
                .("points spread around the line: some persons change place depending on the score."),
                .("use the Thurstonian score, which comes with a standard error.")),
            contrast = c(
                .("see how much classical scoring changes the correlations between traits."),
                .("correlation."),
                .("pairs of traits."),
                .("one color for classical scoring and another for the model."),
                .("classical bars further left: all the comparisons between traits join statements of the same direction, which pushes them down by construction."),
                .("two bars of opposite sign: classical scoring would change the conclusion."),
                .("report the correlations of the model.")),
            contrast_mixed = c(
                .("see how much classical scoring changes the correlations between traits."),
                .("correlation."),
                .("pairs of traits."),
                .("one color for classical scoring and another for the model."),
                .("bars that differ: the classical ones depend on the blocks, because comparisons of the same direction push them down and those of opposite direction push them up."),
                .("two bars of opposite sign: classical scoring would change the conclusion."),
                .("report the correlations of the model.")),
            profile = c(
                .("see how one person stands in each trait next to the rest of the sample."),
                .("score, with its 95% interval."),
                .("traits."),
                .("bands: the middle 50% (dark) and 90% (light) of the persons in this sample; white mark: their median. They are not norms."),
                .("intervals that are narrow next to the bands."),
                .("intervals that overlap between two traits: the profile does not show clearly which is higher."),
                .("describe only the differences that are larger than the error.")),
            plan_recovery = c(
                .("see whether the simulated samples give back the loadings that were assumed."),
                .("assumed loading."),
                .("estimated loading: average of the samples."),
                .("the color and the shape are the trait; the bar holds 95% of the estimates of that statement; dashed line, perfect recovery."),
                .("points on the dashed line, with short bars."),
                .("points that leave the line, or bars that cross zero."),
                .("increase the sample, or change the design if the bias stays.")),
            plan_sizes = c(
                .("see what is gained with more persons and what is not."),
                .("persons in each sample; each step to the right multiplies the size."),
                .("left, typical error of the estimates; right, reliability of the scores."),
                .("one line per result; dashed lines, your targets."),
                .("the error falls below its dashed line, and the reliability is above its own."),
                .("a flat line of reliability below its target: more persons will not raise it."),
                .("choose the size by the error, and the number of blocks by the reliability.")),
            plan_designs = c(
                .("see which design gives more precision for the time it takes."),
                .("minutes to answer, with the seconds per block you declared."),
                .("average reliability of the traits, with large samples."),
                .("the color and the shape tell linked and unlinked designs apart; the name gives the size and the number of blocks; dashed line, your target."),
                .("designs up and to the left: more reliability in less time."),
                .("a design further right that is hardly higher: the extra time is not paid back."),
                .("time real blocks in a pilot before deciding between close designs."))),
        NULL)
    if (is.null(value))
        stop("Unknown help: ", section, "/", key)
    value
}

# Help of a section, before its table: every point has its title.
# ES: Ayuda de una sección, antes de su tabla: cada punto lleva su título.
.tl_help <- function(self, title, key)
    .tl_labeled(self, sprintf(.tl_text(self, "label", "help"), title),
                c(as.list(.tl_help_text(self, "guide", key)),
                  error = .tl_help_text(self, "error", key)))

# Help of a plot: its six points, the marks and the common error if there is one.
# ES: Ayuda de un gráfico: sus seis puntos, las marcas y el error común si lo hay.
.tl_plot_help <- function(self, title, key) {
    text <- as.list(.tl_help_text(self, "plot", key))
    names(text) <- c("objective", "x", "y", "marks", "expected", "warning", "decision")
    # The section of the same name already gives its common error.
    # ES: La sección del mismo nombre ya da su error común.
    if (key %in% c("block_residuals", "classical"))
        text$error <- .tl_help_text(self, "error", key)
    .tl_labeled(self, sprintf(.tl_text(self, "label", "help"), title), text)
}
