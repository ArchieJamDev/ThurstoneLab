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
# Thurstonian Forced-Choice: declaration and preview of the block design.
# ES: Elección forzada thurstoniana: declaración y vista previa del diseño de
# bloques.
#
# Workflow: read the declaration, classify the blocks, lay out the tables
# (.init), check the ranks, draw, interpret (.run). Nothing is estimated.
# ES: Flujo: leer la declaración, clasificar los bloques, preparar las tablas
# (.init), revisar los rangos, dibujar, interpretar (.run). No se estima nada.
#
# Error policy: a design is declared step by step, so an unfinished or wrong
# block never stops the analysis. It keeps its row, says what to correct and is
# left out of the preview.
# ES: Política de errores: un diseño se declara paso a paso, así que un bloque
# sin terminar o equivocado nunca detiene el análisis. Conserva su fila, dice
# qué corregir y queda fuera de la vista previa.
# -----------------------------------------------------------------------------

tfcClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "tfcClass",
    inherit = tfcBase,
    private = list(

        .design = NULL,

        # ---------------------------------------------------------------------
        # Everything but the data check is known before any data arrive, so the
        # tables are complete from the start and do not jump.
        # ES: Todo salvo la revisión de los datos se conoce antes de que lleguen
        # los datos, así que las tablas están completas desde el inicio y no
        # saltan.
        # ---------------------------------------------------------------------
        .init = function() {

            o <- self$options
            design <- .tl_design(o$traits, o$blocks, .("Trait %d"))
            private$.design <- design

            declared <- nrow(design$statements) > 0
            usable <- length(design$usable) > 0
            r <- self$results
            r$intro$setVisible(!declared)
            r$keySummary$setVisible(declared && o$showKeySummary)
            r$designGuide$setVisible(declared && o$showGuides)
            r$design$setVisible(declared)
            r$blockTable$setVisible(declared && nrow(design$blocks) > 0)
            r$balance$setVisible(declared && usable && o$showBalance)
            r$blockMap$setVisible(declared && usable && o$showBlockMap)
            r$pairMatrix$setVisible(declared && usable && o$showPairMatrix)
            r$interpretation$setVisible(declared && usable)
            r$report$setVisible(declared && usable && o$showReport)

            if (!declared) {
                private$.fillIntro()
                return()
            }

            private$.fillDesign(design)
            private$.fillBlocks(design)
            if (usable) {
                private$.fillBalance(design)
                n_rows <- ceiling(length(design$usable) / ceiling(sqrt(length(design$usable) * 1.3)))
                r$blockMap$setSize(680, max(320, 150 * n_rows + 90))
                side <- max(440, 22 * nrow(design$statements) + 160)
                r$pairMatrix$setSize(side, side + 30)
            }
        },

        .run = function() {

            design <- private$.design
            if (nrow(design$statements) == 0)
                return()

            checks <- private$.checkData(design)
            self$results$keySummary$setContent(private$.keySummary(design, checks))
            self$results$designGuide$setContent(
                .tl_html_block(.("Reading the design"), .tl_text(self, "guide", "design")))

            if (length(design$usable) == 0)
                return()

            self$results$blockMap$setState(private$.mapState(design))
            self$results$pairMatrix$setState(private$.matrixState(design))
            private$.interpret(design, checks)
            self$results$report$setContent(paste0(
                .tl_html_block(NULL, .tl_text(self, "report", "intro")),
                "<pre style=\"white-space: pre-wrap;\">", .tl_html_escape(.tl_design_code(design)),
                "</pre>"))
        },

        # ---------------------------------------------------------------------
        # Introduction, shown while no statement is declared.
        # ES: Introducción, visible mientras no se declara ninguna afirmación.
        # ---------------------------------------------------------------------
        .fillIntro = function() {
            txt <- function(key) .tl_text(self, "intro", key)
            self$results$intro$setContent(.tl_html_block(txt("title"), raw = TRUE, text = c(
                .tl_html_list(c(txt("step1"), txt("step2"), txt("step3")), ordered = TRUE),
                .tl_html_block(NULL, c(txt("data"), txt("scope"))))))
        },

        # ---------------------------------------------------------------------
        # Design table.
        # ES: Tabla del diseño.
        # ---------------------------------------------------------------------
        .fillDesign = function(design) {
            s <- design$statements
            type <- switch(design$type,
                none = .("No complete blocks yet"), one = .("Single block"),
                linked = .("Linked blocks"), partial = .("Partially linked blocks"),
                unlinked = .("Unlinked blocks"))
            rows <- list(
                c(.("Statements"), sprintf(.("%d (%d reverse-keyed)"), nrow(s), sum(s$direction < 0))),
                c(.("Traits"), as.character(length(design$traits))),
                c(.("Complete blocks"), sprintf(.("%d of %d"), length(design$usable), nrow(design$blocks))),
                c(.("Comparisons"), sprintf(.("%d (%d between traits)"), nrow(design$pairs),
                                            sum(design$pairs$between))),
                c(.("Type of design"), type))
            if (length(design$usable) > 1)
                rows <- c(rows, list(
                    c(.("Linked groups of blocks"), as.character(design$n_groups)),
                    c(.("Extra blocks needed to link them all"), as.character(design$links_needed))))
            for (i in seq_along(rows))
                self$results$design$addRow(rowKey = i, values = list(
                    element = rows[[i]][1], value = rows[[i]][2]))
        },

        # ---------------------------------------------------------------------
        # One row per declared block, wrong or not, with what to correct.
        # ES: Una fila por bloque declarado, correcto o no, con lo que hay que
        # corregir.
        # ---------------------------------------------------------------------
        .fillBlocks = function(design) {
            s <- design$statements
            status <- c(ok = .("Correct"), single = .("Same trait in all three"),
                        empty = .("Empty: choose three statements"),
                        short = .("Incomplete: choose the missing statements"),
                        repeated = .("Same statement twice: change one"),
                        undeclared = .("Statement in no trait: declare or change it"))
            for (i in seq_len(nrow(design$blocks))) {
                b <- design$blocks[i, ]
                trait <- s$trait[match(b, s$statement)]
                pairs <- design$pairs[design$pairs$block == i, , drop = FALSE]
                usable <- i %in% design$usable
                self$results$blockTable$addRow(rowKey = i, values = list(
                    block = i,
                    statements = paste(ifelse(is.na(b), "–", b), collapse = ", "),
                    traits = paste(ifelse(is.na(trait), "–", trait), collapse = ", "),
                    between = if (usable) sum(pairs$between) else "",
                    opposite = if (usable) sum(pairs$between & pairs$opposite) else "",
                    status = status[[design$status[i]]],
                    ordered = "", tied = "", incomplete = ""))
            }
            self$results$blockTable$setNote("opposite", .("Opposite direction counts the comparisons between traits that join a positive and a reverse-keyed statement."))
        },

        .fillBalance = function(design) {
            s <- design$statements
            for (i in seq_len(nrow(s)))
                self$results$balance$addRow(rowKey = s$statement[i], values = list(
                    statement = s$statement[i], trait = s$trait[i],
                    direction = if (s$direction[i] < 0) .("Reverse") else .("Positive"),
                    times = s$times[i], rivals = if (nzchar(s$rivals[i])) s$rivals[i] else "–"))
        },

        # ---------------------------------------------------------------------
        # Ranks of each usable block. Returns a data frame of counts. A block
        # that is complete in the panel but does not fit the data is no longer
        # "Correct" in the table.
        # ES: Rangos de cada bloque utilizable. Devuelve una tabla de conteos.
        # Un bloque completo en el panel que no encaja con los datos deja de
        # figurar como "Correcto" en la tabla.
        # ---------------------------------------------------------------------
        .checkData = function(design) {
            counts <- lapply(design$usable, function(i) {
                found <- .tl_check_ranks(self$data, design$blocks[i, ])
                values <- lapply(found, function(v) if (is.na(v)) "" else v)
                if (isTRUE(found$tied > 0))
                    values$status <- .("Ties: check these three statements")
                else if (isTRUE(found$ordered == 0))
                    values$status <- .("No complete row of data")
                self$results$blockTable$setRow(rowNo = i, values = values)
                data.frame(block = i, found)
            })
            do.call(rbind, counts)
        },

        .keySummary = function(design, checks) {
            txt <- function(key) .tl_text(self, "key", key)
            list_of <- function(x) paste(x, collapse = ", ")
            s <- design$statements
            status <- design$status
            n_usable <- length(design$usable)

            findings <- if (n_usable == 0 && length(status) > 0)
                sprintf(txt("no_usable"), nrow(s), length(design$traits), length(status))
            else if (n_usable == 0)
                sprintf(txt("no_blocks"), nrow(s), length(design$traits))
            else c(
                sprintf(txt("size"), sum(s$times > 0), length(unique(s$trait[s$times > 0])), n_usable,
                        nrow(design$pairs)),
                switch(design$type,
                    one = txt("type_one"),
                    linked = txt("type_linked"),
                    partial = sprintf(txt("type_partial"), design$n_groups, design$links_needed),
                    unlinked = sprintf(txt("type_unlinked"), design$links_needed)))

            warnings <- character(0)
            warn <- function(key, items) if (length(items) > 0)
                warnings <<- c(warnings, sprintf(txt(key), list_of(items)))
            warn("short", which(status %in% c("empty", "short")))
            warn("repeated_block", which(status == "repeated"))
            declared <- function(b) b %in% s$statement
            warn("undeclared", vapply(which(status == "undeclared"), function(i) {
                b <- design$blocks[i, ]
                paste0(i, " (", paste(b[!declared(b)], collapse = ", "), ")")
            }, character(1)))
            warn("single", which(status == "single"))
            warn("repeated_trait", design$repeated)
            if (length(design$traits) == 1)
                warnings <- c(warnings, txt("one_trait"))
            if (n_usable > 0) {
                warn("unused", s$statement[s$times == 0])
                warn("never", design$never)
                warn("ties", checks$block[which(checks$tied > 0)])
                warn("no_ranks", checks$block[which(checks$ordered + checks$tied == 0)])
                between <- design$pairs[design$pairs$between, , drop = FALSE]
                if (nrow(between) > 0 && !any(between$opposite))
                    warnings <- c(warnings, txt("all_positive"))
            }

            heading <- function(text) paste0(
                "<p style=\"margin: 0.65em 0 0.20em 0; font-weight: bold;\">",
                .tl_html_escape(text), "</p>")
            .tl_html_block(txt("title"), raw = TRUE, text = c(
                heading(txt("h_findings")), .tl_html_list(findings),
                heading(txt("h_warnings")),
                if (length(warnings) > 0) .tl_html_list(warnings)
                else .tl_html_block(NULL, txt("none_warnings"))))
        },

        .interpret = function(design, checks) {
            txt <- function(key) .tl_text(self, "interp", key)
            between <- design$pairs[design$pairs$between, , drop = FALSE]
            # Ready only if every declared block can be used and fits the data.
            # ES: Listo solo si todo bloque declarado sirve y encaja con los
            # datos.
            to_fix <- c(setdiff(seq_along(design$status), design$usable),
                        checks$block[which(checks$tied > 0 | checks$ordered == 0)])
            paragraphs <- c(
                if (any(design$statements$times > 1)) txt("linked")
                else if (design$type == "unlinked") txt("unlinked"),
                if (nrow(between) > 0) {
                    if (any(between$opposite))
                        sprintf(txt("mixed_direction"), sum(between$opposite), nrow(between))
                    else txt("same_direction")
                },
                if (length(to_fix) > 0)
                    sprintf(txt("fix_first"), paste(sort(unique(to_fix)), collapse = ", "))
                else txt("next_step"))
            self$results$interpretation$setContent(.tl_html_block(NULL, paragraphs))
        },

        # ---------------------------------------------------------------------
        # Plots: the state holds only what is drawn, with its translated texts.
        # ES: Gráficos: el estado guarda solo lo que se dibuja, con sus textos
        # traducidos.
        # ---------------------------------------------------------------------
        .mapState = function(design) {
            s <- design$statements
            list(blocks = design$blocks[design$usable, , drop = FALSE], block_no = design$usable,
                 statements = s[c("statement", "trait", "direction")], traits = design$traits,
                 labels = list(
                     trait = .("Trait"), direction = .("Direction"),
                     positive = .("Positive"), reverse = .("Reverse"),
                     caption = if (any(s$times > 1))
                         .("Numbers are blocks. Dark lines join a statement to several blocks.")
                         else .("Numbers are blocks. No statement joins two blocks.")))
        },

        .matrixState = function(design) {
            list(statements = design$statements[c("statement", "trait")],
                 pairs = design$pairs[c("a", "b", "between")], traits = design$traits,
                 labels = list(comparison = .("Compared"), between = .("Between traits"),
                               within = .("Within one trait")))
        },

        .plotBlockMap = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)
            print(.tl_plot_block_map(state, .tl_plot_series_palette(length(state$traits), theme)))
            TRUE
        },

        .plotPairMatrix = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)
            print(.tl_plot_pair_matrix(state, ggtheme, .tl_plot_series_palette(2, theme)))
            TRUE
        }
    )
)
