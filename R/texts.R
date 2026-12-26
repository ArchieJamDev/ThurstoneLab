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
# Text repository.
# ES: Repositorio de textos.
#
# Report strings assembled at runtime, keyed by (section, key), in English
# inside jmvcore's `.()`. The Spanish text is in jamovi/i18n/es.po. `.()` finds
# the analysis in its calling frame, so .tl_text() takes `self` first.
# ES: Textos del informe que se arman en tiempo de ejecución, indexados por
# (sección, clave), en inglés dentro de `.()` de jmvcore. El español está en
# jamovi/i18n/es.po. `.()` busca el análisis en el marco que lo llama, por eso
# .tl_text() recibe `self` primero.
#
# Writing rule: an interpretation says what happened, why, what it means and
# what to do now.
# ES: Regla de redacción: una interpretación dice qué ocurrió, por qué, qué
# significa y qué hacer ahora.
# -----------------------------------------------------------------------------

.tl_text <- function(self, section, key) {
    value <- switch(section,
        intro = switch(key,
            title = .("Declare the questionnaire"),
            step1 = .("Drag each statement once, to the box of the trait it measures. Rename the traits in place and add as many as you need."),
            step2 = .("Each trait box has two lists: positive and reverse-keyed statements. A statement is reverse-keyed when agreeing with it means less of the trait."),
            step3 = .("Press Generate blocks in order, then review the list. Each block has one drop-down per statement, which offers only declared statements."),
            data = .("With boxes, each column holds the rank its statement received within its block (for example 1, 2 or 3). Blocks can have two, three or four statements, the same number in all."),
            text = .("If the columns are not statements, or a statement is in several blocks, choose As text in Declare the design. There you write the traits and the blocks, and the columns can hold ranks, places, paired comparisons, most/least choices or single choices."),
            scope = .("The design is previewed first. When the blocks are right, tick Estimate the model and the scores to fit the Thurstonian IRT model.")),
        key = switch(key,
            title = .("Key findings"),
            h_findings = .("Findings"),
            h_warnings = .("Warnings"),
            none_warnings = .("No problem was found in the declaration."),
            no_blocks = .("%d statements of %d traits are declared, but there are no complete blocks yet. Press Generate blocks in order or add them by hand."),
            no_usable = .("%d statements of %d traits are declared, but none of the %d blocks can be used yet. The warnings say what to correct."),
            size = .("%d statements of %d traits in %d blocks of %d, which give %d comparisons."),
            type_one = .("There is a single block."),
            type_linked = .("The blocks are linked: every block reaches every other through shared statements."),
            type_partial = .("The blocks are partially linked: they form %d separate groups. Extra blocks needed to link them all: %d."),
            type_unlinked = .("The blocks are unlinked: no statement appears in more than one block. Extra blocks needed to link them all: %d."),
            short = .("Incomplete blocks, left out of the preview: %s. Choose the missing statements."),
            long = .("Blocks with more statements than the block size, left out of the preview: %s. The size is %d, the same for all the blocks."),
            unread = .("Lines of the design that could not be read: %s. A trait line is written as Trait: statement, statement."),
            no_columns = .("The design is declared, but not its data. Put the columns of the answers in their box, block after block: this design and format need %d."),
            columns = .("There are %d columns of answers, but this design and format need %d. Check the format, the block size and the columns; nothing is read until they agree."),
            impossible = .("Blocks with values that the declared format does not have: %s. Those answers are left out; check the columns, their order and the format."),
            circular = .("Blocks with circular answers (A over B, B over C and C over A): %s. They give no order, so those persons are left out."),
            extreme = .("Comparisons in which almost everyone agrees (95%% or more): %s. They say little about the traits."),
            wide = .("Blocks with unbalanced desirability: %s. The most desirable statement can win for that reason alone."),
            repeated_block = .("Blocks with the same statement twice, left out of the preview: %s. Change one of the two."),
            undeclared = .("Blocks with a statement that is in no trait, left out of the preview: %s. Put the statement in a trait box or change it."),
            single = .("Blocks whose statements all measure the same trait: %s. They do not compare traits."),
            unused = .("Statements in no complete block: %s."),
            repeated_trait = .("Statements placed in more than one list: %s. Only the first one is used; remove the statement from the others."),
            never = .("Traits that are never compared with each other: %s."),
            all_positive = .("All the comparisons between traits join statements of the same direction. With few traits this can leave the scores close to ipsative (see Interpretation)."),
            one_trait = .("Only one trait has statements. Comparisons between traits need at least two."),
            ties = .("Blocks with ties in the data: %s. Ranks given within a block never tie, so check that these are the blocks that were administered. If you generated them in order, look for a statement missing from the trait boxes: it shifts all the blocks after it."),
            no_ranks = .("Blocks without any complete row of data: %s.")),
        guide = switch(key,
            design = .("Read the type of design first. Linked blocks share statements, so comparisons of different blocks inform the same parameters. Unlinked blocks can also be scored with the Thurstonian IRT model; linking adds information, it is not a condition for scores that compare persons.")),
        interp = switch(key,
            linked = .("Linking. Because the blocks share statements, the comparisons of one block also inform the parameters of the others, and the raw loadings and mean utilities of linked blocks are on one scale. Linking is not what makes the scores comparable between persons: that depends more on the direction of the statements."),
            linked_boxes = .("Linking. Some statements are in more than one block. They were answered once in each block, so the data need one column per statement and block, and the boxes read only one column per statement. Choose As text in Declare the design to declare those columns."),
            choices = .("Choices. In %d of the %d comparisons almost everyone prefers the same statement. Such a comparison hardly distinguishes persons. Check whether one of the two statements is much more desirable, and reword or move it."),
            desirability = .("Desirability. The statements of blocks %s differ in declared desirability more than you accept. The choice can then reflect which statement sounds better rather than the traits, and faking is easier. Exchange statements between blocks or reword them."),
            unlinked = .("Linking. Each statement appears in one block. The Thurstonian IRT model can give scores that compare persons from unlinked blocks (Brown & Maydeu-Olivares, 2011; see References), so linking is not mandatory. It does add information, which matters most with few blocks and few traits."),
            same_direction = .("Direction. Every comparison between traits joins statements of the same direction. These comparisons inform mainly about the differences between traits, not about their level, so with few traits the scores can stay partially ipsative and be less accurate (Brown & Maydeu-Olivares, 2011; Bürkner et al., 2019; see References). Before collecting data, consider more traits or some comparisons of opposite direction."),
            mixed_direction = .("Direction. %d of the %d comparisons between traits join statements of opposite direction. They help to recover the level of each trait and not only the differences between traits (Brown & Maydeu-Olivares, 2011). Their cost is that a reverse-keyed statement next to positive ones is easier to recognize as undesirable, so check that the block stays balanced in desirability (Bürkner et al., 2019; Jansen & Schulze, 2024; see References)."),
            fix_first = .("Next step. This design is not ready for estimation. First correct blocks %s: the table of blocks says what is wrong with each one. The R code below declares only the complete blocks, including those with ties."),
            next_step = .("Next step. If the block map matches the questionnaire that was administered, the design is ready for estimation: tick Estimate the model and the scores."),
            fit_good = .("Fit. The model reproduces the choices closely (CFI of at least .95 and RMSEA of at most .06, rough guidelines of Hu & Bentler, 1999; see References). This supports the declared structure, but it does not show that the scores compare persons well: that depends on the direction of the statements and on the reliability."),
            fit_poor = .("Fit. The model does not reproduce the choices closely (CFI below .95 or RMSEA above .06, rough guidelines of Hu & Bentler, 1999; see References). Some statements may not measure only their trait, or may differ much in desirability within their block. Start with the statements marked in the table of loadings, and take the scores with caution."),
            fit_none = .("Fit. The design is too small to test the model: after the correction there are no degrees of freedom left, so the fit says nothing for or against it. More blocks would allow the test."),
            loadings_ok = .("Loadings. Every statement goes in its declared direction, is clearly different from zero and reaches .30. Compare statements by their standardized loadings; the raw ones depend on the scale fixed in each block."),
            loadings_review = .("Loadings. Statements to review: %s. A low or imprecise loading means that choosing the statement says little about its trait in this format, even if it works on a rating scale. Reword or replace it, and keep the block balanced."),
            correlations = .("Trait correlations. The strongest one is between %s and %s (r = %.2f). These are estimates for the traits, not for the scores, so they are free of the distortion that classical forced-choice scoring adds. Values near 1 or -1 suggest traits that are hard to separate."),
            correlations_none = .("Trait correlations. No correlation between traits is clearly different from zero: every confidence interval includes it. This does not prove that the traits are independent; the width of the intervals shows how large a correlation could still be. These are estimates for the traits, not for the scores."),
            classical = .("Classical and Thurstonian scores. The average correlation between traits is %.2f with classical scoring and %.2f in the model. In classical scoring the points that one trait wins are lost by another, which pushes the correlations down. Use the classical scores only to describe the order of the traits within a person."),
            classical_mixed = .("Classical and Thurstonian scores. The average correlation between traits is %.2f with classical scoring and %.2f in the model. Classical correlations depend on how the blocks were built. A comparison of the same direction (%d here) gives the point to one of the two traits, which pushes their correlation down; one of opposite direction (%d here) gives it to both or to neither, which pushes it up. Use the correlations of the model, and the Thurstonian scores to compare persons."),
            scores = .("Scores. The mean of each trait is 0 and its standard deviation 1 in the model, and the scores are pulled toward 0 when a person's answers give little information. The least reliable trait is %s (%.2f). The standard error belongs to each person: a decision on one person should not rest on a difference smaller than its error."),
            curve = .("Precision along the trait. Scores with a reliability of at least .70, a rough guideline: %s. Outside those scores each person is measured with more error, so a cut-off point there separates persons badly. To gain precision at one end, add blocks whose choices are still in doubt for persons at that end."),
            ipsative = .("Use of the scores. All the comparisons between traits join statements of the same direction, so the scores can stay partially ipsative even with a good fit, and their reliability is overestimated. Do not use them to rank persons; use them, at most, to describe the order of the traits within a person."),
            normative = .("Use of the scores. They are relative to this sample. The module gives no norms or cut-off points; selecting persons with these scores needs external norms and validity evidence.")),
        plot = switch(key,
            map = .("Each number is a block, joined to its statements. Color: trait. Triangle: reverse-keyed statement. No statement joins two blocks."),
            map_linked = .("Each number is a block, joined to its statements. Color: trait. Triangle: reverse-keyed statement. Dark lines: a statement that appears in several blocks and links them."),
            matrix = .("A colored cell: the statements of its row and column are compared in a block (a number says in how many, if more than one). White: never compared. Grey: a statement with itself. The lines separate the traits."),
            choices = .("Each bar is a comparison, named block: first > second statement. Right of 0.50 more persons prefer the first; left of it, the second. Beyond the dashed lines (0.05 and 0.95) almost everyone agrees and the comparison says little about the traits."),
            desirability = .("Each line is a block and each point a statement, at the value you entered. The longer the line, the more the statements differ in desirability. Thick line: more than you accept (%s)."),
            correlations = .("Each cell is the correlation between two traits estimated by the model. The stronger the color, the further from 0; the two colors are the two signs. Grey: a trait with itself. The table gives the intervals."),
            loadings = .("Each point is the loading of a statement, with its %s%% interval. Expected: positive statements right of zero and reverse-keyed ones left. The further from zero, the better the statement measures its trait; if the line crosses zero, its loading is not clear."),
            utilities = .("Each point is the mean utility of a statement, with its %s%% interval: further right, it attracts more choices whatever the traits. Empty circle: the first statement of each scale, fixed at 0. Compare statements only within one scale."),
            residuals = .("Each point is a pair of comparisons. On the line, the model reproduces their correlation; the further from it, the worse. The names mark the largest differences, up to three, if they are above 0.10."),
            block_residuals = .("Each bar is the typical difference between the observed and expected correlations of the comparisons of a block. Longer bars: blocks to review first. Dashed line: 0.10, a rough guideline."),
            scores = .("Each bar counts the persons with that score; 0 is the mean of the trait in the model. Shaded band: one typical standard error to each side of the mean. The wider it is next to the distribution, the less the scores tell the persons apart."),
            precision = .("Each bar is the reliability of the scores of a trait, from 0 to 1, with their typical standard error (SE) written inside. Dashed line: 0.70, a rough guideline; below it, a score is rarely enough for decisions on single persons."),
            curve = .("Each line is the typical standard error of the persons with that score, between the lowest and the highest score of this sample. The lower the line, the more precise the score. Dashed line: a reliability of 0.70, a rough guideline; above it, a score is rarely enough for decisions on single persons."),
            impact = .("Each point is how far the mean of a group is from that of %s, in standard deviations of the reference, with its %s%% interval. If the line crosses zero, the difference is not clear. Blocks that work differently are not used."),
            dif = .("Each point is how much the probability of preferring the first statement changes from %s to the other group, in persons with the same traits. At zero, the comparison works the same in both. A triangle marks the blocks with a clear difference: review their statements first."),
            classical = .("Each point is a person, and r is the correlation between the two scores. The more the points spread around the line, the more the order of the persons changes from one score to the other."),
            contrast = .("Each pair of bars is the correlation between two traits, with classical scoring and in the model. All the comparisons between traits join statements of the same direction, so classical scoring pushes the correlations down by construction."),
            contrast_mixed = .("Each pair of bars is the correlation between two traits, with classical scoring and in the model. The classical one depends on the blocks: comparisons of the same direction push it down and those of opposite direction push it up."),
            profile = .("Each point is the score of this person in a trait, with its 95% interval. Bands: the middle 50% (dark) and 90% (light) of the persons in this sample; white mark: their median. They describe this sample and are not norms.")),
        report = switch(key,
            intro = .("R code that declares this design for ThurMod (tested with version 1.1.20). The numbers are the positions in statements; direction is 1 for positive and -1 for reverse-keyed statements, and ThurMod does not read it."),
            partial = .("R code that declares this design for ThurMod. The estimation is not included, because the comparisons that the answers leave unknown were completed by multiple imputation with the module's own code."),
            estimation = .("R code that declares this design and repeats the estimation with ThurMod and lavaan. The data must be in an object called data. The scores are not included: ThurstoneLab computes them with its own code, because get.scores() of ThurMod 1.1.20 reads the thresholds and the unique variances differently from the estimated model.")),
        model = switch(key,
            guide_title = .("Reading the model"),
            guide_fit = .("Fit. The degrees of freedom, p, CFI and RMSEA are corrected because ranking three or more statements makes some comparisons redundant. The SRMR needs no correction."),
            guide_loadings = .("Loadings. Positive statements should have positive loadings and reverse-keyed statements negative ones. Compare the standardized ones."),
            guide_scores = .("Scores. Typical SE is the root mean square of the standard errors. Reliability is the part of the variance that is not error: near 1 is precise, and below about .70 it is seldom enough to report single persons."),
            rows = .("Persons without a valid answer in every block, left out of the estimation and of the scores: %d of %d."),
            curve = .("Typical standard error of the persons with each score; empty where nobody in this sample has that score. The reliability at a score is 1 minus the square of its error, and .70 is a rough guideline."),
            coding_low = .("The scores take the lowest number of each block as the most preferred statement. Check it: with the opposite coding the fit is the same, but every score changes its sign."),
            coding_high = .("The scores take the highest number of each block as the most preferred statement. Check it: with the opposite coding the fit is the same, but every score changes its sign."),
            sample = .("There are %.1f persons per free parameter. With fewer than 5, a rough guideline, the estimates are unstable."),
            found = .("Model estimated with %d persons: CFI = %s, RMSEA = %s."),
            found_nofit = .("Model estimated with %d persons. Its fit cannot be tested."),
            found_scores = .("Reliability of the scores: %s."),
            blocks = .("The model was not estimated. First correct blocks %s; the table of blocks says what is wrong with each one."),
            linked = .("The model was not estimated. These statements are in more than one block: %s. That needs one column of data per statement and block: choose As text in Declare the design."),
            repeated_pair = .("The model was not estimated. These pairs of statements are together in more than one block: %s. Each pair can be compared in one block only."),
            pairs_two_traits = .("The model was not estimated. With blocks of two and only two traits the loadings cannot be told apart (Brown & Maydeu-Olivares, 2011). Use blocks of three or four, or a third trait."),
            too_small = .("The model was not estimated. The design has more parameters than its comparisons can determine. It needs more blocks."),
            no_answers = .("The model was not estimated. There are no answers to read: the data have no rows, or the columns of the answers are missing or do not fit the design. The warnings say how many columns are needed."),
            imputed = .("The answers leave some comparisons unknown. They were completed %d times by multiple imputation from the model, and the results were pooled. The fit is an average and is optimistic, because the completed part comes from the model itself."),
            linked_se = .("The same statement brings the same error to all its blocks, so the standard errors were corrected by simulation (multiplied by up to %.2f)."),
            no_person = .("Row %d has no scores, so its profile cannot be drawn."),
            one_trait = .("The model was not estimated. It needs statements of at least two traits."),
            few_statements = .("The model was not estimated. Each trait needs at least two statements in the blocks. Traits with only one: %s."),
            few_rows = .("The model was not estimated. Only %d of %d persons have a valid answer in every block. The declared blocks are probably not the ones that were administered: look at the ties in the table of blocks."),
            few_persons = .("The model was not estimated. Only %d persons have a valid answer in every block."),
            constant = .("The model was not estimated. Everybody answered these comparisons in the same way, so they give no information: %s. Remove or replace one of the two statements."),
            failed = .("The model could not be estimated. lavaan stopped with this message: %s"),
            unusable = .("The solution cannot be used, so no scores are given. %s"),
            unusable_group = .("Its solution cannot be used, so it is not compared. Usually the group is too small for the number of statements. %s"),
            not_converged = .("The estimation did not converge. Usual causes are few persons, few blocks or only positive statements."),
            held = .("The estimated unique variance of these statements was slightly negative, which is impossible but can come from sampling error alone: %s. It was kept at 0.05 and the model was estimated again. Interpret them with care: a loading so close to 1 is rarely real."),
            undetermined = .("The data do not determine these traits: %s. None of their loadings can be told apart from zero, even if the fit is good. Usual causes are few persons, few blocks or only positive statements."),
            no_se = .("The standard errors of some statements could not be computed, a sign that the data do not identify the model: %s."),
            negative_variance = .("Some statements have a unique variance of zero or less, which is impossible: %s."),
            extreme_loading = .("Some statements have a loading near 1, as if they had no error: %s."),
            correlations = .("The correlations between traits are too close to 1 or -1 to separate the traits: %s. This is frequent with few traits and only positive statements, even when the fit is good."),
            contrary = .("These statements clearly go against their declared direction: %s. Check whether they are in the right list, positive or reverse-keyed.")),
        groups = switch(key,
            partial = .("The groups were not compared. The comparison needs the complete order of each block, and these answers leave comparisons unknown."),
            one_group = .("The groups were not compared. The variable has a single group."),
            many_groups = .("The groups were not compared. The variable has more than ten groups; use one with fewer."),
            small_group = .("It has %d persons with a valid answer in every block, and the comparison needs at least 200."),
            failed = .("Its comparison with the reference could not be computed."),
            reference = .("The reference is %s, the first level of the variable. To change it, reorder the levels in the data. The fit is that of the model estimated in each group on its own."),
            without = .("Persons without a group, left out of the comparison: %d."),
            levels = .("Equal loadings: loadings and unique variances are the same in both groups. Equal thresholds: the thresholds are too, once the loadings are taken as equal. Rejected: p below .05. With large samples small differences are rejected too, so look at the size of the change in the table of blocks."),
            scale = .("In standard deviations of %s. Ratio of SD: standard deviation of the group divided by that of the reference. Blocks that work differently are left out, except in With every block."),
            size = .("p adjusted with Holm's method over all the tests of each pair of groups. Change: for persons with the same traits, how much the probability of preferring one statement to the other changes between the groups, on average and without its sign (0.10 is 10 points in 100). The difference belongs to the block: the data cannot tell which of its statements causes it."),
            too_many = .("Half or more of the blocks work differently in %s, so too few are left to put the traits of both groups on one scale. Do not compare the means of these groups."),
            small = .("Groups with fewer than 500 persons: %s. The comparison then misses differences that are not large, so finding none is not proof that there are none."),
            found_none = .("%s: no block works clearly differently."),
            found_some = .("%s: %d of %d blocks work clearly differently: %s."),
            equal = .("Comparison of groups. %s: no block works clearly differently, so the differences in the traits can be interpreted. This does not prove that all the blocks are equal; it says that the data show no clear difference."),
            different = .("Comparison of groups. %s: persons with the same traits choose differently in %d of the blocks (%s). The largest change is in %s – %s, %.0f points in 100 on average. Review the wording of those blocks, and whether one statement means something else or is more desirable in one of the groups."),
            means_none = .("Differences in the traits. %s: no difference in means is clearly different from zero."),
            means = .("Differences in the traits. %s: the means clearly differ in %s, in standard deviations of the reference. They come from the model, without the blocks that work differently, and are more accurate than comparing the means of the scores."),
            use = .("The scores in the data take every block as equal in all the groups. If some blocks work differently, do not compare persons of different groups with them.")),
        choices = switch(key,
            partial = .("Persons: those whose answer tells this comparison. They are not a random part of the sample, so the proportion does not describe all of it.")),
        others = switch(key,
            rule = .("Rule declared beforehand: a model fits worse than the IRT model when its CFI is more than .010 lower or its RMSEA more than .015 higher (Chen, 2007; rough guidelines, proposed for another kind of comparison). Between models that fit as well, prefer the one with fewer parameters. The scores always come from the IRT model."),
            utilities = .("Mean utility: how much a statement attracts choices, whatever the person's traits. It is relative to the first statement of its scale, fixed at 0, so compare only statements of the same scale."),
            partial = .("not available, because the answers leave comparisons unknown."),
            unlinked = .("not identified, because it needs all the blocks linked by shared statements."),
            large = .("not estimated: with more than 15 statements it has too many covariances."),
            pairs = .("not identified with blocks of two."),
            not_converged = .("the estimation did not converge."),
            not_identified = .("the data do not identify it.")),
        methods = switch(key,
            design = .("%d persons answered %d statements of %d traits in %d blocks of %d; %d statements were reverse-keyed."),
            format_ranks = .("They ranked the statements of each block."),
            format_places = .("They ordered the statements of each block."),
            format_pairs = .("They chose one statement in every pair of each block."),
            format_best_worst = .("They marked the most and the least preferred statement of each block."),
            format_best = .("They marked the most preferred statement of each block."),
            linked = .("Some statements appeared in several blocks."),
            imputed = .("The comparisons that the answers left unknown were completed %d times by multiple imputation from the model, with parameters drawn from their sampling distribution, and the results were pooled with Rubin's rules; the fit measures are averages."),
            fit_pairs = .("The fit was χ²(%d) = %.2f, p %s, CFI = %.3f, RMSEA = %.3f, 90%% CI [%.3f, %.3f], SRMR = %.3f."),
            linked_se = .("Their standard errors were multiplied by a factor obtained by simulation, because repeated statements bring the same error to several blocks."),
            model = .("The answers were recoded as %d paired comparisons and a Thurstonian IRT model (Brown & Maydeu-Olivares, 2011) was estimated with %s and theta parameterization in lavaan %s (Rosseel, 2012), with syntax generated by ThurMod %s (Jansen, 2026). The starting values of the loadings followed the declared direction of the statements."),
            fit = .("With degrees of freedom corrected for redundant comparisons (Jansen & Schulze, 2024), the fit was χ²(%d) = %.2f, p %s, CFI = %.3f, RMSEA = %.3f, 90%% CI [%.3f, %.3f], SRMR = %.3f."),
            loadings = .("Standardized loadings ranged from %.2f to %.2f in absolute value."),
            scores = .("Trait scores were the mode of the posterior distribution, with the likelihood of the complete answer to each block (Yousfi, 2020) and a normal prior with the estimated trait correlations. Their empirical reliability was %s."),
            curve = .("The precision along each trait was computed from the information of the complete answer to each block (Frick, 2023) and of the prior."),
            groups = .("The groups %s were compared with %s as the reference. The model was estimated in each group separately (free baseline; Lee et al., 2021), and the parameters were compared once the means and standard deviations of the traits were allowed to differ. Equal loadings and equal thresholds were tested with scaled and shifted statistics (Asparouhov & Muthén, 2010), and each block with Wald tests adjusted with Holm's method, with the remaining blocks as anchors."),
            coding_low = .("The lowest number marked the most preferred statement."),
            coding_high = .("The highest number marked the most preferred statement."),
            excluded = .("%d persons without a valid answer in every block were excluded.")),
        NULL)

    if (is.null(value))
        stop("Unknown text: ", section, "/", key)
    value
}
