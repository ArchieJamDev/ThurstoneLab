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
            scope = .("This prototype previews the design. It does not estimate the Thurstonian model or scores.")),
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
            next_step = .("Next step. If the block map matches the questionnaire that was administered, the design is ready for estimation. ThurstoneLab does not estimate it yet; the R code below declares the same design for the ThurMod package.")),
        report = switch(key,
            intro = .("R code that declares this design for ThurMod (tested with version 1.1.20). The numbers are the positions in statements; direction is 1 for positive and -1 for reverse-keyed statements, and ThurMod does not read it.")),
        NULL)

    if (is.null(value))
        stop("Unknown text: ", section, "/", key)
    value
}
