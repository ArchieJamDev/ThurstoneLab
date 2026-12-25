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
            step3 = .("Press Generate blocks in order, then review the list. Each block has three drop-downs that offer only declared statements."),
            data = .("Each column holds the rank its statement received within its block (for example 1, 2 or 3). Columns of paired comparisons and most/least choices are not read yet."),
            scope = .("The design is previewed first. When the blocks are right, tick Estimate the model and the scores to fit the Thurstonian IRT model.")),
        key = switch(key,
            title = .("Key findings"),
            h_findings = .("Findings"),
            h_warnings = .("Warnings"),
            none_warnings = .("No problem was found in the declaration."),
            no_blocks = .("%d statements of %d traits are declared, but there are no complete blocks yet. Press Generate blocks in order or add them by hand."),
            no_usable = .("%d statements of %d traits are declared, but none of the %d blocks can be used yet. The warnings say what to correct."),
            size = .("%d statements of %d traits in %d blocks of three, which give %d comparisons."),
            type_one = .("There is a single block."),
            type_linked = .("The blocks are linked: every block reaches every other through shared statements."),
            type_partial = .("The blocks are partially linked: they form %d separate groups. Extra blocks of three needed to link them all: %d."),
            type_unlinked = .("The blocks are unlinked: no statement appears in more than one block. Extra blocks of three needed to link them all: %d."),
            short = .("Incomplete blocks, left out of the preview: %s. Choose the missing statements."),
            repeated_block = .("Blocks with the same statement twice, left out of the preview: %s. Change one of the two."),
            undeclared = .("Blocks with a statement that is in no trait, left out of the preview: %s. Put the statement in a trait box or change it."),
            single = .("Blocks whose three statements measure the same trait: %s. They do not compare traits."),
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
            linked = .("Linking. Because the blocks share statements, the comparisons of one block also inform the parameters of the others. If the shared statements were ranked again in each block, the data need one column per block for them; this prototype reads one column per statement, so its check of the data holds only when that column gives the order in every block."),
            unlinked = .("Linking. Each statement appears in one block. The Thurstonian IRT model can give scores that compare persons from unlinked blocks (Brown & Maydeu-Olivares, 2011; see References), so linking is not mandatory. It does add information, which matters most with few blocks and few traits."),
            same_direction = .("Direction. Every comparison between traits joins statements of the same direction. These comparisons inform mainly about the differences between traits, not about their level, so with few traits the scores can stay partially ipsative and be less accurate (Brown & Maydeu-Olivares, 2011; Bürkner et al., 2019; see References). Before collecting data, consider more traits or some comparisons of opposite direction."),
            mixed_direction = .("Direction. %d of the %d comparisons between traits join statements of opposite direction. They help to recover the level of each trait and not only the differences between traits (Brown & Maydeu-Olivares, 2011). Their cost is that a reverse-keyed statement next to positive ones is easier to recognize as undesirable, so check that the block stays balanced in desirability (Bürkner et al., 2019; Jansen & Schulze, 2024; see References)."),
            fix_first = .("Next step. This design is not ready for estimation. First correct blocks %s: the table of blocks says what is wrong with each one. The R code below declares only the complete blocks, including those with ties."),
            next_step = .("Next step. If the block map matches the questionnaire that was administered, the design is ready for estimation: tick Estimate the model and the scores."),
            fit_good = .("Fit. The model reproduces the choices closely (CFI of at least .95 and RMSEA of at most .06, orientative values of Hu & Bentler, 1999; see References). This supports the declared structure, but it does not show that the scores compare persons well: that depends on the direction of the statements and on the reliability."),
            fit_poor = .("Fit. The model does not reproduce the choices closely (CFI below .95 or RMSEA above .06, orientative values of Hu & Bentler, 1999; see References). Some statements may not measure only their trait, or may differ much in desirability within their block. Start with the statements marked in the table of loadings, and take the scores with caution."),
            fit_none = .("Fit. The design is too small to test the model: after the correction there are no degrees of freedom left, so the fit says nothing for or against it. More blocks would allow the test."),
            loadings_ok = .("Loadings. Every statement goes in its declared direction, is clearly different from zero and reaches .30. Compare statements by their standardized loadings; the raw ones depend on the scale fixed in each block."),
            loadings_review = .("Loadings. Statements to review: %s. A low or imprecise loading means that choosing the statement says little about its trait in this format, even if it works on a rating scale. Reword or replace it, and keep the block balanced."),
            correlations = .("Trait correlations. The strongest one is between %s and %s (r = %.2f). These are estimates for the traits, not for the scores, so they are free of the negative values that classical forced-choice scoring forces. Values near 1 or -1 suggest traits that are hard to separate."),
            correlations_none = .("Trait correlations. No correlation between traits is clearly different from zero: every confidence interval includes it. This does not prove that the traits are independent; the width of the intervals shows how large a correlation could still be. These are estimates for the traits, not for the scores."),
            scores = .("Scores. The mean of each trait is 0 and its standard deviation 1 in the model, and the scores are pulled toward 0 when a person's answers give little information. The least reliable trait is %s (%.2f). The standard error belongs to each person: a decision on one person should not rest on a difference smaller than its error."),
            ipsative = .("Use of the scores. All the comparisons between traits join statements of the same direction, so the scores can stay partially ipsative even with a good fit, and their reliability is overestimated. Do not use them to rank persons; use them, at most, to describe the order of the traits within a person."),
            normative = .("Use of the scores. They are relative to this sample. The module gives no norms or cut-off points; selecting persons with these scores needs external norms and validity evidence.")),
        report = switch(key,
            intro = .("R code that declares this design for ThurMod (tested with version 1.1.20). The numbers are the positions in statements; direction is 1 for positive and -1 for reverse-keyed statements, and ThurMod does not read it."),
            estimation = .("R code that declares this design and repeats the estimation with ThurMod and lavaan. The data must be in an object called data. The scores are not included: ThurstoneLab computes them with its own code, because get.scores() of ThurMod 1.1.20 reads the thresholds and the unique variances differently from the estimated model.")),
        model = switch(key,
            guide_title = .("Reading the model"),
            guide_fit = .("Fit. The degrees of freedom, p, CFI and RMSEA are corrected because ranking three statements makes some comparisons redundant. The SRMR needs no correction."),
            guide_loadings = .("Loadings. Positive statements should have positive loadings and reverse-keyed statements negative ones. Compare the standardized ones."),
            guide_scores = .("Scores. Typical SE is the root mean square of the standard errors. Reliability is the part of the variance that is not error: near 1 is precise, and below about .70 it is seldom enough to report single persons."),
            rows = .("Persons without a strict order in every block, left out of the estimation and of the scores: %d of %d."),
            coding_low = .("The scores take the lowest number of each block as the most preferred statement. Check it: with the opposite coding the fit is the same, but every score changes its sign."),
            coding_high = .("The scores take the highest number of each block as the most preferred statement. Check it: with the opposite coding the fit is the same, but every score changes its sign."),
            sample = .("There are %.1f persons per free parameter. With fewer than 5, an orientative value, the estimates are unstable."),
            found = .("Model estimated with %d persons: CFI = %s, RMSEA = %s."),
            found_nofit = .("Model estimated with %d persons. Its fit cannot be tested."),
            found_scores = .("Reliability of the scores: %s."),
            blocks = .("The model was not estimated. First correct blocks %s; the table of blocks says what is wrong with each one."),
            linked = .("The model was not estimated. These statements are in more than one block: %s. That needs one column of data per statement and block, which this version cannot read."),
            one_trait = .("The model was not estimated. It needs statements of at least two traits."),
            few_statements = .("The model was not estimated. Each trait needs at least two statements in the blocks. Traits with only one: %s."),
            few_rows = .("The model was not estimated. Only %d of %d persons have a strict order in every block. The declared blocks are probably not the ones that were administered: look at the ties in the table of blocks."),
            few_persons = .("The model was not estimated. Only %d persons have a strict order in every block."),
            constant = .("The model was not estimated. Everybody answered these comparisons in the same way, so they give no information: %s. Remove or replace one of the two statements."),
            failed = .("The model could not be estimated. lavaan stopped with this message: %s"),
            unusable = .("The solution cannot be used, so no scores are given. %s"),
            not_converged = .("The estimation did not converge. Usual causes are few persons, few blocks or only positive statements."),
            no_se = .("The standard errors of some statements could not be computed, a sign that the data do not identify the model: %s."),
            negative_variance = .("Some statements have a unique variance of zero or less, which is impossible: %s."),
            extreme_loading = .("Some statements have a loading near 1, as if they had no error: %s."),
            correlations = .("The correlations between traits are too close to 1 or -1 to separate the traits: %s. This is frequent with few traits and only positive statements, even when the fit is good."),
            contrary = .("These statements clearly go against their declared direction: %s. Check whether they are in the right list, positive or reverse-keyed.")),
        methods = switch(key,
            design = .("%d persons ranked %d statements of %d traits in %d blocks of three; %d statements were reverse-keyed."),
            model = .("The ranks were recoded as %d paired comparisons and a Thurstonian IRT model (Brown & Maydeu-Olivares, 2011) was estimated with %s and theta parameterization in lavaan %s (Rosseel, 2012), with syntax generated by ThurMod %s (Jansen, 2026). The starting values of the loadings followed the declared direction of the statements."),
            fit = .("With degrees of freedom corrected for redundant comparisons (Jansen & Schulze, 2024), the fit was χ²(%d) = %.2f, p %s, CFI = %.3f, RMSEA = %.3f, 90%% CI [%.3f, %.3f], SRMR = %.3f."),
            loadings = .("Standardized loadings ranged from %.2f to %.2f in absolute value."),
            scores = .("Trait scores were the mode of the posterior distribution, with the likelihood of the complete order of each block (Yousfi, 2020) and a normal prior with the estimated trait correlations. Their empirical reliability was %s."),
            coding_low = .("The lowest number marked the most preferred statement."),
            coding_high = .("The highest number marked the most preferred statement."),
            excluded = .("%d persons without a strict order in every block were excluded.")),
        NULL)

    if (is.null(value))
        stop("Unknown text: ", section, "/", key)
    value
}
