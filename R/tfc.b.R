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
# Thurstonian Forced-Choice: block design, estimation of the model and scores.
# ES: Elección forzada thurstoniana: diseño de bloques, estimación del modelo y
# puntuaciones.
#
# Workflow: read the declaration, classify the blocks, lay out the tables
# (.init), check the ranks, estimate and score if asked, draw, interpret (.run).
# ES: Flujo: leer la declaración, clasificar los bloques, preparar las tablas
# (.init), revisar los rangos, estimar y puntuar si se pide, dibujar,
# interpretar (.run).
#
# Error policy: a design is declared step by step, so an unfinished or wrong
# block never stops the analysis. It keeps its row, says what to correct and is
# left out of the preview. The model is not estimated until every block is
# right; the notice above the fit table says why. A solution that converges but
# cannot be used gives no scores.
# ES: Política de errores: un diseño se declara paso a paso, así que un bloque
# sin terminar o equivocado nunca detiene el análisis. Conserva su fila, dice
# qué corregir y queda fuera de la vista previa. El modelo no se estima hasta que
# todos los bloques están bien; el aviso sobre la tabla de ajuste dice por qué.
# Una solución que converge pero no se puede usar no da puntuaciones.
# -----------------------------------------------------------------------------

tfcClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "tfcClass",
    inherit = tfcBase,
    private = list(

        .design = NULL,
        .unread = character(0),
        .wide = integer(0),

        # ---------------------------------------------------------------------
        # The declaration, from the boxes or from the text.
        # ES: La declaración, desde las cajas o desde el texto.
        # ---------------------------------------------------------------------
        .asText = function() self$options$declare == "text",

        .readDesign = function() {
            o <- self$options
            size <- c(two = 2, three = 3, four = 4)[[o$blockSize]]
            if (!private$.asText())
                return(.tl_design(o$traits, o$blocks, .("Trait %d"), size))
            read <- .tl_read_text(o$designText)
            private$.unread <- read$unread
            .tl_design(read$traits, read$blocks, .("Trait %d"), size)
        },

        .format = function() if (private$.asText()) self$options$format else "ranks",

        .highest = function() private$.format() == "ranks" && self$options$rankOrder == "highest",

        # ---------------------------------------------------------------------
        # Everything but the data check is known before any data arrive, so the
        # tables are complete from the start and do not jump.
        # ES: Todo salvo la revisión de los datos se conoce antes de que lleguen
        # los datos, así que las tablas están completas desde el inicio y no
        # saltan.
        # ---------------------------------------------------------------------
        .init = function() {

            o <- self$options
            design <- private$.readDesign()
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
            private$.layOutModel(design)
            if (usable) {
                private$.fillBalance(design)
                n_rows <- ceiling(length(design$usable) / ceiling(sqrt(length(design$usable) * 1.3)))
                r$blockMap$setSize(680, max(350, 150 * n_rows + 120))
                side <- max(440, 22 * nrow(design$statements) + 160)
                r$pairMatrix$setSize(side, side + 90)
                r$choicePlot$setSize(640, max(310, 17 * nrow(design$pairs) + 160))
            }
            r$choicePlot$setVisible(declared && usable && o$showChoices)
            r$choices$setVisible(declared && usable && o$showChoices)
            wished <- declared && usable && length(unlist(.tl_read_values(o$desirability))) > 0
            r$desirabilityTable$setVisible(wished)
            r$desirabilityPlot$setVisible(wished)
            if (wished)
                private$.fillDesirability(design)
            if (declared && usable && o$showChoices)
                for (i in seq_len(nrow(design$pairs)))
                    r$choices$addRow(rowKey = i, values = list(
                        block = design$pairs$block[i], first = design$pairs$a[i],
                        second = design$pairs$b[i]))
        },

        .run = function() {

            design <- private$.design
            if (nrow(design$statements) == 0)
                return()

            answers <- private$.readAnswers(design)
            checks <- private$.checkData(design, answers)
            private$.fillChoices(design, answers)
            model <- if (self$options$estimate && nrow(design$blocks) > 0)
                private$.model(design, answers)
            self$results$keySummary$setContent(private$.keySummary(design, answers, checks, model))
            self$results$designGuide$setContent(
                .tl_html_block(.("Reading the design"), .tl_text(self, "guide", "design")))

            if (length(design$usable) == 0)
                return()

            self$results$blockMap$setState(private$.mapState(design))
            self$results$pairMatrix$setState(private$.matrixState(design))
            private$.interpret(design, answers, checks, model)
            code <- .tl_design_code(design)
            partial <- isTRUE(model$partial)
            estimated <- !is.null(model$loadings) && !partial
            if (estimated)
                code <- paste(code, .tl_estimation_code(
                    self$options$estimator, private$.highest(), private$.format(),
                    if (private$.asText()) self$options$answers,
                    Filter(function(m) is.null(m$problem), model$others), model$held), sep = "\n\n")
            self$results$report$setContent(paste0(
                .tl_html_block(NULL, .tl_text(self, "report",
                    if (estimated) "estimation" else if (partial) "partial" else "intro")),
                "<pre style=\"white-space: pre-wrap;\">", .tl_html_escape(code), "</pre>"))
        },

        # ---------------------------------------------------------------------
        # Introduction, shown while no statement is declared.
        # ES: Introducción, visible mientras no se declara ninguna afirmación.
        # ---------------------------------------------------------------------
        .fillIntro = function() {
            txt <- function(key) .tl_text(self, "intro", key)
            self$results$intro$setContent(.tl_html_block(txt("title"), raw = TRUE, text = c(
                .tl_html_list(c(txt("step1"), txt("step2"), txt("step3")), ordered = TRUE),
                .tl_html_block(NULL, c(txt("data"), txt("text"), txt("scope"))))))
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
            status <- c(ok = .("Correct"), single = .("Same trait in the whole block"),
                        empty = .("Empty: choose the statements"),
                        long = .("More statements than the block size"),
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
                    ordered = "", tied = "", incomplete = "", impossible = "", circular = ""))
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
        # Answers to the usable blocks (.tl_answers()), or NULL without data.
        # ES: Respuestas a los bloques utilizables, o NULL sin datos.
        # ---------------------------------------------------------------------
        .readAnswers = function(design) {
            columns <- if (private$.asText()) as.character(unlist(self$options$answers))
            if (length(design$usable) == 0 || is.null(self$data) || nrow(self$data) == 0 ||
                (private$.asText() && length(columns) == 0))
                return(NULL)
            .tl_answers(design, self$data, columns, private$.format(), private$.highest())
        },

        # ---------------------------------------------------------------------
        # Counts of each usable block, as a data frame. A block that is complete
        # in the panel but does not fit the data is no longer "Correct" in the
        # table.
        # ES: Conteos de cada bloque utilizable, en una tabla. Un bloque completo
        # en el panel que no encaja con los datos deja de figurar como "Correcto"
        # en la tabla.
        # ---------------------------------------------------------------------
        .checkData = function(design, answers) {
            if (is.null(answers$status))
                return(NULL)
            count <- function(k, codes) sum(answers$status[, k] %in% codes)
            counts <- lapply(seq_along(design$usable), function(k) {
                found <- list(ordered = count(k, c("ordered", "partial")), tied = count(k, "tied"),
                              incomplete = count(k, "incomplete"), impossible = count(k, "invalid"),
                              circular = count(k, "circular"))
                values <- found
                if (found$impossible > 0)
                    values$status <- .("Impossible values: check the columns and the format")
                else if (found$tied > 0)
                    values$status <- .("Ties: check these statements")
                else if (found$ordered == 0)
                    values$status <- .("No complete row of data")
                self$results$blockTable$setRow(rowNo = design$usable[k], values = values)
                data.frame(block = design$usable[k], found)
            })
            do.call(rbind, counts)
        },

        .fillChoices = function(design, answers) {
            if (!self$options$showChoices || is.null(answers$status))
                return()
            found <- .tl_choices(design, answers)
            for (i in seq_len(nrow(found)))
                self$results$choices$setRow(rowNo = i, values = list(
                    n = found$n[i], p = if (is.na(found$p[i])) "" else found$p[i],
                    review = if (found$extreme[i]) .("Almost everyone agrees") else ""))
            if (.tl_untold(answers$format, design$size) > 0)
                self$results$choices$setNote("partial", .tl_text(self, "choices", "partial"))
            self$results$choicePlot$setState(list(
                choices = found[!is.na(found$p), ],
                labels = list(x = .("Proportion that prefers the first statement"),
                              fine = .("Informative"), extreme = .("Almost everyone agrees"),
                              caption = .tl_text(self, "plot", "choices"))))
        },

        # ---------------------------------------------------------------------
        # Declared desirability of the statements of each block.
        # ES: Deseabilidad declarada de las afirmaciones de cada bloque.
        # ---------------------------------------------------------------------
        .fillDesirability = function(design) {
            r <- self$results
            read <- .tl_read_values(self$options$desirability)
            found <- .tl_desirability(design, read$values, self$options$desirabilityGap)
            private$.wide <- found$range$block[found$range$wide]
            for (i in seq_len(nrow(found$range))) {
                p <- found$points[found$points$block == found$range$block[i], ]
                missing <- p$statement[is.na(p$value)]
                complete <- length(missing) == 0
                name <- function(at) sprintf("%s (%s)", p$statement[at], format(p$value[at]))
                r$desirabilityTable$addRow(rowKey = i, values = list(
                    block = found$range$block[i],
                    lowest = if (complete) name(which.min(p$value)) else "",
                    highest = if (complete) name(which.max(p$value)) else "",
                    range = if (complete) found$range$range[i] else "",
                    review = if (!complete)
                        sprintf(.("No value for %s"), private$.list(missing))
                        else if (found$range$wide[i]) .("Unbalanced") else ""))
            }
            unknown <- setdiff(names(read$values), design$statements$statement)
            if (length(c(read$unread, unknown)) > 0)
                r$desirabilityTable$setNote("unread", sprintf(
                    .("Lines that match no statement or have no number: %s."),
                    paste(c(read$unread, unknown), collapse = "; ")))
            r$desirabilityTable$setNote("source", sprintf(
                .("The values are the ones you entered; the module does not compute them. A block is unbalanced when its range is larger than %s."),
                format(self$options$desirabilityGap)))
            r$desirabilityPlot$setSize(640, max(280, 36 * nrow(found$range) + 150))
            points <- found$points[!is.na(found$points$value), ]
            points$trait <- design$statements$trait[match(points$statement, design$statements$statement)]
            r$desirabilityPlot$setState(list(
                points = points, wide = private$.wide, traits = design$traits,
                labels = list(x = .("Declared desirability"), y = .("Block"), trait = .("Trait"),
                              caption = sprintf(.tl_text(self, "plot", "desirability"), format(self$options$desirabilityGap)))))
        },

        # "2", "2 and 6", "2, 6 and 8".
        # ES: "2", "2 y 6", "2, 6 y 8".
        .list = function(x) {
            n <- length(x)
            if (n < 2)
                return(as.character(x))
            sprintf(.("%s and %s"), paste(x[-n], collapse = ", "), x[n])
        },

        .keySummary = function(design, answers, checks, model = NULL) {
            txt <- function(key) .tl_text(self, "key", key)
            list_of <- private$.list
            s <- design$statements
            status <- design$status
            n_usable <- length(design$usable)

            findings <- if (n_usable == 0 && length(status) > 0)
                sprintf(txt("no_usable"), nrow(s), length(design$traits), length(status))
            else if (n_usable == 0)
                sprintf(txt("no_blocks"), nrow(s), length(design$traits))
            else c(
                sprintf(txt("size"), sum(s$times > 0), length(unique(s$trait[s$times > 0])), n_usable,
                        design$size, nrow(design$pairs)),
                switch(design$type,
                    one = txt("type_one"),
                    linked = txt("type_linked"),
                    partial = sprintf(txt("type_partial"), design$n_groups, design$links_needed),
                    unlinked = sprintf(txt("type_unlinked"), design$links_needed)))

            warnings <- character(0)
            warn <- function(key, items) if (length(items) > 0)
                warnings <<- c(warnings, sprintf(txt(key), list_of(items)))
            warn("unread", private$.unread)
            warn("short", which(status %in% c("empty", "short")))
            if (any(status == "long"))
                warnings <- c(warnings, sprintf(txt("long"), list_of(which(status == "long")),
                                                design$size))
            if (private$.asText() && n_usable > 0) {
                if (length(self$options$answers) == 0)
                    warnings <- c(warnings, sprintf(txt("no_columns"), .tl_format_width(
                        private$.format(), design$size) * nrow(design$blocks)))
                else if (!is.null(answers$expected))
                    warnings <- c(warnings, sprintf(txt("columns"), as.integer(answers$found),
                                                    as.integer(answers$expected)))
            }
            warn("repeated_block", which(status == "repeated"))
            declared <- function(b) b %in% s$statement
            warn("undeclared", vapply(which(status == "undeclared"), function(i) {
                b <- design$blocks[i, ]
                paste0(i, " (", list_of(b[!declared(b)]), ")")
            }, character(1)))
            warn("single", which(status == "single"))
            warn("repeated_trait", design$repeated)
            if (length(design$traits) == 1)
                warnings <- c(warnings, txt("one_trait"))
            if (n_usable > 0) {
                warn("unused", s$statement[s$times == 0])
                warn("never", design$never)
                warn("ties", checks$block[which(checks$tied > 0)])
                warn("impossible", checks$block[which(checks$impossible > 0)])
                warn("circular", checks$block[which(checks$circular > 0)])
                warn("no_ranks", checks$block[which(checks$ordered + checks$tied +
                                                        checks$impossible + checks$circular == 0)])
                warn("wide", private$.wide)
                if (!is.null(answers$status)) {
                    agreed <- .tl_choices(design, answers)
                    agreed <- agreed[agreed$extreme, ]
                    warn("extreme", paste(agreed$a, agreed$b, sep = " – "))
                }
                between <- design$pairs[design$pairs$between, , drop = FALSE]
                if (nrow(between) > 0 && !any(between$opposite))
                    warnings <- c(warnings, txt("all_positive"))
            }

            if (!is.null(model)) {
                said <- private$.modelFindings(model)
                findings <- c(findings, said$findings)
                warnings <- c(warnings, said$warnings)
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

        .interpret = function(design, answers, checks, model = NULL) {
            txt <- function(key) .tl_text(self, "interp", key)
            between <- design$pairs[design$pairs$between, , drop = FALSE]
            # Ready only if every declared block can be used and fits the data.
            # ES: Listo solo si todo bloque declarado sirve y encaja con los
            # datos.
            to_fix <- c(setdiff(seq_along(design$status), design$usable),
                        checks$block[which(checks$tied > 0 | checks$impossible > 0 |
                                                       checks$ordered == 0)])
            paragraphs <- c(
                if (any(design$statements$times > 1))
                    txt(if (private$.asText()) "linked" else "linked_boxes")
                else if (design$type == "unlinked") txt("unlinked"),
                if (nrow(between) > 0) {
                    if (any(between$opposite))
                        sprintf(txt("mixed_direction"), sum(between$opposite), nrow(between))
                    else txt("same_direction")
                },
                if (length(private$.wide) > 0)
                    sprintf(txt("desirability"), private$.list(private$.wide)),
                if (!is.null(answers$status)) {
                    extreme <- .tl_choices(design, answers)$extreme
                    if (any(extreme)) sprintf(txt("choices"), sum(extreme), length(extreme))
                },
                if (length(to_fix) > 0)
                    sprintf(txt("fix_first"), private$.list(sort(unique(to_fix))))
                else if (!self$options$estimate && !is.null(checks)) txt("next_step"),
                if (length(model$loadings) > 0 && length(model$problems) == 0)
                    private$.interpretModel(design, model, any(between$opposite)))
            self$results$interpretation$setContent(.tl_html_block(NULL, paragraphs))
        },

        # ---------------------------------------------------------------------
        # Rows of the model tables. They depend only on the declared design.
        # ES: Filas de las tablas del modelo. Solo dependen del diseño declarado.
        # ---------------------------------------------------------------------
        .layOutModel = function(design) {
            o <- self$options
            r <- self$results
            on <- o$estimate && nrow(design$blocks) > 0
            r$fit$setVisible(on)
            if (!on)
                return()
            ready <- all(design$status == "ok") && length(design$traits) > 1 &&
                (private$.asText() || all(design$statements$times <= 1))
            r$modelGuide$setVisible(ready && o$showGuides)
            for (name in c("correlations", "loadings", "scores"))
                r[[name]]$setVisible(ready)
            others <- private$.wantedModels()
            r$modelsTable$setVisible(ready && length(others) > 0)
            r$utilities$setVisible(ready && o$modelLmean)
            r$utilityPlot$setVisible(ready && o$modelLmean)
            r$correlationPlot$setVisible(ready && o$showCorrelationPlot)
            r$residualPlot$setVisible(ready && o$showResiduals)
            r$blockResidualPlot$setVisible(ready && o$showResiduals)
            r$precisionPlot$setVisible(ready && o$showPrecision)
            r$classicalPlot$setVisible(ready && o$showClassical)
            r$contrastPlot$setVisible(ready && o$showContrast)
            r$profilePlot$setVisible(ready && o$person > 0)
            r$loadingPlot$setVisible(ready && o$showLoadingPlot)
            r$thresholds$setVisible(ready && o$showThresholds)
            r$scorePlot$setVisible(ready && o$showScorePlot)
            r$methods$setVisible(ready && o$showMethods)
            if (!ready)
                return()

            s <- design$statements
            used <- unique(as.vector(t(design$blocks)))
            for (i in seq_along(used)) {
                at <- match(used[i], s$statement)
                r$loadings$addRow(rowKey = i, values = list(
                    block = which(rowSums(design$blocks == used[i]) > 0)[1], statement = used[i], trait = s$trait[at],
                    direction = if (s$direction[at] < 0) .("Reverse") else .("Positive")))
            }
            for (i in seq_len(nrow(design$pairs)))
                r$thresholds$addRow(rowKey = i, values = list(block = design$pairs$block[i]))
            for (name in c("irt", others))
                r$modelsTable$addRow(rowKey = name, values = list(model = private$.modelName(name)))
            if (o$modelLmean)
                for (i in seq_along(used))
                    r$utilities$addRow(rowKey = i, values = list(
                        statement = used[i], trait = s$trait[match(used[i], s$statement)]))
            traits <- design$traits[design$traits %in% s$trait[s$times > 0]]
            for (trait in traits)
                r$scores$addRow(rowKey = trait, values = list(trait = trait))
            if (length(traits) > 1) {
                combos <- utils::combn(traits, 2)
                for (i in seq_len(ncol(combos)))
                    r$correlations$addRow(rowKey = i, values = list(
                        first = combos[1, i], second = combos[2, i]))
            }
            level <- sprintf(.("%s%% confidence interval"), format(o$ciWidth))
            for (name in c("correlations", "loadings", "thresholds", "utilities"))
                for (column in c("lower", "upper"))
                    r[[name]]$getColumn(column)$setSuperTitle(level)
            r$loadingPlot$setSize(640, max(350, 19 * length(used) + 180))
            r$utilityPlot$setSize(640, max(350, 19 * length(used) + 180))
            high <- 110 + 230 * ceiling(length(traits) / 3)
            r$scorePlot$setSize(680, high)
            r$classicalPlot$setSize(680, high + 20)
            side <- max(360, 70 * length(traits) + 160)
            r$correlationPlot$setSize(side + 60, side + 60)
            r$contrastPlot$setSize(640, max(240, 34 * choose(length(traits), 2) + 170))
            r$precisionPlot$setSize(640, max(260, 40 * length(traits) + 150))
            r$profilePlot$setSize(640, max(280, 46 * length(traits) + 160))
            r$blockResidualPlot$setSize(640, max(280, 22 * nrow(design$blocks) + 150))
        },

        .wantedModels = function() {
            o <- self$options
            c("lmean", "uc", "simple2", "simple3", "simple5")[
                c(o$modelLmean, o$modelUc, o$modelSimple2, o$modelSimple3, o$modelSimple5)]
        },

        .modelName = function(model) switch(model,
            irt = .("Thurstonian IRT"), lmean = .("Latent means (lmean)"),
            uc = .("Unrestricted thresholds (uc)"), simple2 = .("Case II, no traits (simple2)"),
            simple3 = .("Case III, no traits (simple3)"), simple5 = .("Case V, no traits (simple5)")),

        # ---------------------------------------------------------------------
        # Estimates and scores once, and keeps the tables in the state of the fit
        # table, so changing what is shown does not estimate again.
        # ES: Estima y puntúa una vez, y guarda las tablas en el estado de la
        # tabla de ajuste, para que cambiar lo que se muestra no estime de nuevo.
        # ---------------------------------------------------------------------
        .model = function(design, answers) {
            # Without answers there is nothing to estimate yet; the warnings say
            # which columns are missing.
            # ES: Sin respuestas todavía no hay nada que estimar; las advertencias
            # dicen qué columnas faltan.
            if (length(design$usable) > 0 && is.null(answers$status)) {
                private$.hideModel()
                .tl_notice(self, "fit", .tl_text(self, "model", "no_answers"), before = TRUE)
                return(list(problem = list(code = "no_answers")))
            }
            state <- self$results$fit$state
            model <- state
            if (is.null(model)) {
                checkpoint <- function() private$.checkpoint()
                input <- if (length(design$usable) > 0) .tl_model_input(design, answers)
                problem <- .tl_estimation_problem(design, input, !private$.asText())
                if (!is.null(problem))
                    model <- list(problem = problem)
                else {
                    checkpoint()
                    model <- .tl_fit_model(input, self$options$estimator,
                                           self$options$ciWidth / 100, checkpoint)
                    checkpoint()
                    if (!is.null(model$loadings) && length(model$problems) == 0) {
                        model$scores <- .tl_scores(
                            input$y[input$used, , drop = FALSE], input$blocks, model$pars,
                            model$correlation, checkpoint)
                        if (any(design$statements$times > 1)) {
                            model$factor <- .tl_linked_factor(input, model$pars, model$correlation,
                                                              checkpoint)
                            model$scores$se <- sweep(model$scores$se, 2, model$factor, `*`)
                        }
                    }
                    model$classical <- .tl_classical(input)
                }
                model$traits <- input$traits
                model$used <- input$used
                model$n_total <- input$n_total
                model$partial <- isTRUE(input$partial)
                self$results$fit$setState(model)
            }

            problem <- private$.modelProblem(model)
            if (!is.null(problem))
                .tl_notice(self, "fit", problem, before = TRUE)
            if (is.null(model$loadings)) {
                private$.hideModel()
                return(model)
            }
            private$.fillModel(design, model)
            if (is.null(model$scores)) {
                for (name in c("scores", "scorePlot", "precisionPlot", "classicalPlot",
                               "contrastPlot", "profilePlot"))
                    self$results[[name]]$setVisible(FALSE)
            } else
                private$.fillScores(design, model)
            model$others <- private$.fillOthers(design, answers, model)
            private$.fillMethods(design, model)
            model
        },

        .hideModel = function() {
            for (name in c("modelGuide", "correlations", "correlationPlot", "loadings", "loadingPlot",
                           "modelsTable", "utilities", "utilityPlot", "thresholds", "residualPlot",
                           "blockResidualPlot", "scores", "scorePlot", "precisionPlot",
                           "classicalPlot", "contrastPlot", "profilePlot", "methods"))
                self$results[[name]]$setVisible(FALSE)
        },

        # ---------------------------------------------------------------------
        # ThurMod's other models. Each one is estimated once and kept in the state
        # of its table, so asking for another does not repeat the ones done.
        # ES: Los otros modelos de ThurMod. Cada uno se estima una vez y se guarda
        # en el estado de su tabla, así que pedir otro no repite los ya hechos.
        # ---------------------------------------------------------------------
        .fillOthers = function(design, answers, model) {
            wanted <- private$.wantedModels()
            if (length(wanted) == 0)
                return(NULL)
            r <- self$results
            table <- r$modelsTable
            done <- table$state
            if (is.null(done))
                done <- list()
            input <- NULL
            for (name in setdiff(wanted, names(done))) {
                if (is.null(input))
                    input <- .tl_model_input(design, answers)
                private$.checkpoint()
                done[[name]] <- .tl_fit_other(input, name, self$options$estimator,
                                              self$options$ciWidth / 100, model)
                table$setState(done)
            }
            columns <- c("chisq", "df", "p", "cfi", "rmsea", "srmr")
            shown <- function(x) lapply(x, function(v) if (is.finite(v)) v else "")
            table$setRow(rowKey = "irt", values = c(shown(as.list(model$fit[columns])),
                                                    free = model$n_free, comment = "–"))
            for (name in wanted) {
                one <- done[[name]]
                if (!is.null(one$problem)) {
                    table$setRow(rowKey = name, values = c(
                        stats::setNames(as.list(rep("", 7)), c(columns, "free")),
                        comment = .("Not computable")))
                    table$setNote(name, sprintf("%s: %s", private$.modelName(name),
                                                .tl_text(self, "others", one$problem)))
                    next
                }
                table$setRow(rowKey = name, values = c(
                    shown(as.list(one$fit[columns])), free = one$n_free,
                    comment = private$.against(name, one$fit, model$fit)))
            }
            table$setNote("rule", .tl_text(self, "others", "rule"))

            if ("lmean" %in% wanted) {
                u <- done$lmean$utilities
                r$utilities$setVisible(!is.null(u))
                r$utilityPlot$setVisible(!is.null(u))
                if (!is.null(u))
                    private$.fillUtilities(design, u, model$traits)
            }
            done[wanted]
        },

        # Declared beforehand: a loss of CFI of more than .010 or a rise of RMSEA
        # of more than .015 (Chen, 2007) counts as fitting worse.
        # ES: Declarado de antemano: una pérdida de CFI mayor que 0,010 o una subida
        # del RMSEA mayor que 0,015 (Chen, 2007) cuenta como peor ajuste.
        .against = function(name, fit, irt) {
            if (name == "uc")
                return(.("The same model written in another way"))
            if (!all(is.finite(c(fit$cfi, fit$rmsea, irt$cfi, irt$rmsea))))
                return(.("Cannot be compared"))
            if (irt$cfi - fit$cfi > 0.010 || fit$rmsea - irt$rmsea > 0.015)
                return(.("Fits worse"))
            if (fit$cfi - irt$cfi > 0.010 || irt$rmsea - fit$rmsea > 0.015)
                return(.("Fits better"))
            .("Fits as well")
        },

        .fillUtilities = function(design, u, traits) {
            r <- self$results
            scale <- if (max(u$group) == 1) rep(.("All"), nrow(u))
                else vapply(u$group, function(g) {
                    blocks <- design$usable[design$groups == g]
                    sprintf(if (length(blocks) == 1) .("Block %s") else .("Blocks %s"),
                            private$.list(blocks))
                }, character(1))
            shown <- function(v) if (is.finite(v)) v else ""
            for (i in seq_len(nrow(u)))
                r$utilities$setRow(rowNo = i, values = list(
                    group = scale[i], mean = u$mean[i],
                    se = if (u$reference[i]) .("fixed") else shown(u$se[i]),
                    lower = shown(u$lower[i]), upper = shown(u$upper[i])))
            r$utilities$setNote("scale", .tl_text(self, "others", "utilities"))
            r$utilityPlot$setState(list(
                utilities = data.frame(u, scale = factor(scale, levels = unique(scale))),
                traits = traits,
                labels = list(x = .("Mean utility"), trait = .("Trait"),
                              caption = sprintf(.tl_text(self, "plot", "utilities"), format(self$options$ciWidth)))))
        },

        # ---------------------------------------------------------------------
        # What stopped the estimation or withholds the scores, or NULL.
        # ES: Lo que impidió la estimación o retiene las puntuaciones, o NULL.
        # ---------------------------------------------------------------------
        .modelProblem = function(model) {
            txt <- function(key) .tl_text(self, "model", key)
            list_of <- private$.list
            # [[ ]]: with $, a missing `problem` would be read as `problems`.
            # ES: [[ ]]: con $, un `problem` ausente se leería como `problems`.
            if (!is.null(model[["problem"]])) {
                p <- model[["problem"]]
                return(switch(p$code,
                    one_trait = , pairs_two_traits = , too_small = , no_answers = txt(p$code),
                    few_rows = sprintf(txt("few_rows"), p$used, p$total),
                    few_persons = sprintf(txt("few_persons"), p$used),
                    sprintf(txt(p$code), list_of(p$items))))
            }
            if (!is.null(model$error))
                return(sprintf(txt("failed"), model$error))
            if (length(model$problems) == 0)
                return(NULL)
            each <- vapply(model$problems, function(p)
                if (is.null(p$items)) txt(p$code) else sprintf(txt(p$code), list_of(p$items)),
                character(1))
            sprintf(txt("unusable"), paste(each, collapse = " "))
        },

        .fillModel = function(design, model) {
            r <- self$results
            # Values that do not exist stay empty, never NaN.
            # ES: Los valores que no existen quedan vacíos, nunca NaN.
            shown <- function(x) lapply(x, function(v)
                if (is.numeric(v) && !is.finite(v)) "" else v)

            f <- model$fit
            r$fit$setRow(rowNo = 1, values = shown(c(as.list(f), n = model$n, free = model$n_free)))
            if (design$size > 2)
                r$fit$setNote("corrected", .("df, p, CFI and RMSEA are corrected for the redundant comparisons."))
            if (isTRUE(model$partial))
                r$fit$setNote("partial", sprintf(.tl_text(self, "model", "imputed"), model$imputations))

            l <- model$loadings
            review <- c(contrary = .("Against its direction"), imprecise = .("Interval includes zero"),
                        low = .("Below .30"))
            flags <- .tl_loading_flags(l)
            for (i in seq_len(nrow(l)))
                r$loadings$setRow(rowNo = i, values = shown(list(
                    std = l$std[i], stdSe = l$std_se[i], lower = l$lower[i], upper = l$upper[i],
                    p = l$p[i], raw = l$loading[i],
                    review = if (nzchar(flags[i])) review[[flags[i]]] else "")))
            if (any(design$statements$times > 1))
                r$loadings$setNote("linked", .("Statements in several blocks are listed once, with their first block."))
            r$loadings$setNote("raw", .("Compare statements by the standardized loading: the raw one depends on the scale fixed in each block."))

            cor <- model$correlations
            for (i in seq_len(nrow(cor)))
                r$correlations$setRow(rowNo = i, values = shown(
                    as.list(cor[i, c("first", "second", "r", "se", "lower", "upper", "p")])))
            t <- model$thresholds
            for (i in seq_len(nrow(t)))
                r$thresholds$setRow(rowNo = i, values = shown(
                    as.list(t[i, c("first", "second", "preferred", "threshold", "se", "lower",
                                   "upper")])))
            cl <- list(r = cor, traits = model$traits, labels = list(
                fill = "r", caption = .tl_text(self, "plot", "correlations")))
            r$correlationPlot$setState(cl)
            if (self$options$showResiduals)
                private$.residualStates(model)
            r$loadingPlot$setState(list(
                loadings = l[c("statement", "trait", "direction", "std", "lower", "upper")],
                traits = model$traits,
                labels = list(x = .("Standardized loading"), direction = .("Declared direction"),
                              positive = .("Positive"), reverse = .("Reverse"),
                              caption = sprintf(.tl_text(self, "plot", "loadings"), format(self$options$ciWidth)))))
            r$modelGuide$setContent(.tl_html_block(
                .tl_text(self, "model", "guide_title"),
                c(.tl_text(self, "model", "guide_fit"), .tl_text(self, "model", "guide_loadings"),
                  .tl_text(self, "model", "guide_scores"))))
        },

        .residualStates = function(model) {
            r <- self$results
            block <- model$thresholds$block
            res <- model$residuals
            of <- function(k) paste(model$thresholds$first[k], model$thresholds$second[k], sep = " – ")
            size <- abs(res$observed - res$expected)
            worst <- order(-size)[seq_len(min(3, length(size)))]
            worst <- worst[size[worst] > 0.10]
            r$residualPlot$setState(list(
                observed = res$observed, expected = res$expected,
                worst = data.frame(x = res$expected[worst], y = res$observed[worst],
                                   label = paste(of(res$a[worst]), of(res$b[worst]), sep = " / ")),
                labels = list(x = .("Expected by the model"), y = .("Observed"),
                              caption = .tl_text(self, "plot", "residuals"))))
            r$blockResidualPlot$setState(list(
                blocks = .tl_block_residuals(res, block),
                labels = list(x = .("Root mean square residual"), y = .("Block"),
                              caption = .tl_text(self, "plot", "block_residuals"))))
        },

        .fillScores = function(design, model) {
            r <- self$results
            s <- model$scores
            reliability <- .tl_reliability(s)
            typical <- sqrt(colMeans(s$se^2, na.rm = TRUE))
            for (k in seq_along(model$traits)) {
                x <- s$score[, k]
                r$scores$setRow(rowKey = model$traits[k], values = list(
                    n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE),
                    min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE), se = typical[k],
                    reliability = reliability[k]))
            }
            if (private$.format() == "ranks")
                r$scores$setNote("coding", .tl_text(self, "model",
                    if (private$.highest()) "coding_high" else "coding_low"))
            if (!is.null(model$factor))
                r$scores$setNote("linked", sprintf(.tl_text(self, "model", "linked_se"),
                                                   max(model$factor)))
            left_out <- model$n_total - length(model$used)
            if (left_out > 0)
                r$scores$setNote("rows", sprintf(.tl_text(self, "model", "rows"),
                                                 left_out, model$n_total))
            r$scorePlot$setState(list(
                score = s$score, traits = model$traits, mean = colMeans(s$score, na.rm = TRUE),
                se = typical,
                labels = list(x = .("Score"), y = .("Persons"),
                              caption = .tl_text(self, "plot", "scores"))))

            classical <- model$classical[model$used, , drop = FALSE]
            ipsative <- .tl_directions(design)[["opposite"]] == 0
            pairs <- .tl_trait_pairs(length(model$traits))
            r$classicalPlot$setState(list(
                classical = classical, score = s$score, traits = model$traits,
                labels = list(x = .("Classical score (points)"), y = .("Thurstonian score"),
                              caption = .tl_text(self, "plot", "classical"))))
            r$contrastPlot$setState(list(
                pair = paste(model$traits[pairs[, 1]], model$traits[pairs[, 2]], sep = " – "),
                classical = suppressWarnings(stats::cor(classical))[pairs],
                model = model$correlation[pairs],
                labels = list(x = .("Correlation"), classical = .("Classical scores"),
                              model = .("Thurstonian model"),
                              caption = .tl_text(self, "plot",
                                                 if (ipsative) "contrast" else "contrast_mixed"))))
            r$precisionPlot$setState(list(
                traits = model$traits, reliability = as.vector(reliability), se = as.vector(typical),
                labels = list(x = .("Reliability"), se = .("Typical SE %.2f"),
                              caption = .tl_text(self, "plot", "precision"))))
            private$.profileState(model)

            if (self$options$classicalOV && r$classicalOV$isNotFilled()) {
                keys <- seq_along(model$traits)
                r$classicalOV$set(
                    keys = keys, titles = sprintf(.("%s classical"), model$traits),
                    descriptions = sprintf(
                        if (ipsative)
                            .("Classical (ipsative) score of %s: only for comparisons within a person")
                        else .("Classical score of %s: points won in the blocks"),
                        model$traits),
                    measureTypes = rep("continuous", length(keys)))
                r$classicalOV$setRowNums(rownames(self$data))
                for (k in keys)
                    r$classicalOV$setValues(index = k, model$classical[, k])
            }
            if (self$options$scoresOV && r$scoresOV$isNotFilled()) {
                n_traits <- length(model$traits)
                keys <- seq_len(2 * n_traits)
                r$scoresOV$set(
                    keys = keys,
                    titles = c(sprintf(.("%s score"), model$traits),
                               sprintf(.("%s SE"), model$traits)),
                    descriptions = c(
                        sprintf(.("Thurstonian IRT score of %s"), model$traits),
                        sprintf(.("Standard error of the score of %s"), model$traits)),
                    measureTypes = rep("continuous", 2 * n_traits))
                r$scoresOV$setRowNums(rownames(self$data))
                values <- matrix(NA_real_, model$n_total, 2 * n_traits)
                values[model$used, ] <- cbind(s$score, s$se)
                for (k in keys)
                    r$scoresOV$setValues(index = k, values[, k])
            }
        },

        # ---------------------------------------------------------------------
        # One person against the group. The person is given by the row number
        # that jamovi shows, which filters do not change.
        # ES: Una persona frente al grupo. La persona se indica con el número de
        # fila que muestra jamovi, que los filtros no cambian.
        # ---------------------------------------------------------------------
        .profileState = function(model) {
            person <- self$options$person
            if (person < 1)
                return()
            at <- match(match(as.character(person), rownames(self$data)), model$used)
            if (is.na(at) || anyNA(model$scores$score[at, ])) {
                self$results$profilePlot$setVisible(FALSE)
                .tl_notice(self, "profilePlot", sprintf(.tl_text(self, "model", "no_person"),
                                                        as.integer(person)), error = FALSE)
                return()
            }
            group <- apply(model$scores$score, 2, stats::quantile, c(0.05, 0.25, 0.5, 0.75, 0.95),
                           na.rm = TRUE)
            self$results$profilePlot$setState(list(
                traits = model$traits, score = model$scores$score[at, ], se = model$scores$se[at, ],
                group = unname(group),
                labels = list(title = sprintf(.("Row %d"), as.integer(person)), x = .("Score"),
                              caption = .tl_text(self, "plot", "profile"))))
        },

        # ---------------------------------------------------------------------
        # Methods paragraph, from the values of this run.
        # ES: Párrafo de métodos, con los valores de esta ejecución.
        # ---------------------------------------------------------------------
        .fillMethods = function(design, model) {
            if (length(model$problems) > 0) {
                self$results$methods$setVisible(FALSE)
                return()
            }
            txt <- function(key) .tl_text(self, "methods", key)
            version <- function(package) as.character(utils::packageVersion(package))
            f <- model$fit
            left_out <- model$n_total - length(model$used)
            self$results$methods$setContent(.tl_html_block(NULL, paragraphs = FALSE, text = c(
                sprintf(txt("design"), as.integer(model$n), nrow(model$loadings),
                        length(model$traits), length(design$usable), design$size,
                        sum(model$loadings$direction < 0)),
                txt(paste0("format_", private$.format())),
                if (private$.format() == "ranks")
                    txt(if (private$.highest()) "coding_high" else "coding_low"),
                if (any(design$statements$times > 1)) txt("linked"),
                if (left_out > 0) sprintf(txt("excluded"), as.integer(left_out)),
                sprintf(txt("model"), nrow(model$thresholds), self$options$estimator,
                        version("lavaan"), version("ThurMod")),
                if (isTRUE(model$partial)) sprintf(txt("imputed"), model$imputations),
                if (is.finite(f$rmsea))
                    sprintf(txt(if (design$size > 2) "fit" else "fit_pairs"), as.integer(f$df), f$chisq,
                            if (f$p < 0.001) "< .001" else sprintf("= %.3f", f$p),
                            f$cfi, f$rmsea, f$lower, f$upper, f$srmr),
                sprintf(txt("loadings"), min(abs(model$loadings$std)), max(abs(model$loadings$std))),
                sprintf(txt("scores"), private$.reliabilities(model)),
                if (!is.null(model$factor)) txt("linked_se"))))
        },

        .reliabilities = function(model)
            private$.list(sprintf("%.2f (%s)", .tl_reliability(model$scores), model$traits)),

        .modelFindings = function(model) {
            txt <- function(key) .tl_text(self, "model", key)
            problem <- private$.modelProblem(model)
            if (is.null(model$loadings))
                return(list(warnings = problem))
            left_out <- model$n_total - length(model$used)
            per_parameter <- model$n / model$n_free
            list(
                findings = c(
                    if (is.finite(model$fit$rmsea))
                        sprintf(txt("found"), as.integer(model$n), sprintf("%.3f", model$fit$cfi),
                                sprintf("%.3f", model$fit$rmsea))
                    else sprintf(txt("found_nofit"), as.integer(model$n)),
                    if (isTRUE(model$partial)) sprintf(txt("imputed"), model$imputations),
                    if (!is.null(model$scores))
                        sprintf(txt("found_scores"), private$.reliabilities(model))),
                warnings = c(
                    problem,
                    if (length(model$held) > 0)
                        sprintf(txt("held"), private$.list(model$loadings$statement[model$held])),
                    if (left_out > 0) sprintf(txt("rows"), as.integer(left_out),
                                              as.integer(model$n_total)),
                    if (per_parameter < 5) sprintf(txt("sample"), per_parameter)))
        },

        .interpretClassical = function(design, model) {
            r <- suppressWarnings(stats::cor(model$classical[model$used, , drop = FALSE]))
            pairs <- .tl_trait_pairs(length(model$traits))
            if (!self$options$showClassical || !all(is.finite(r[pairs])))
                return(NULL)
            means <- c(mean(r[pairs]), mean(model$correlation[pairs]))
            n <- .tl_directions(design)
            if (n[["opposite"]] == 0)
                sprintf(.tl_text(self, "interp", "classical"), means[1], means[2])
            else sprintf(.tl_text(self, "interp", "classical_mixed"), means[1], means[2],
                         n[["same"]], n[["opposite"]])
        },

        .interpretModel = function(design, model, opposite) {
            txt <- function(key) .tl_text(self, "interp", key)
            f <- model$fit
            flagged <- model$loadings$statement[nzchar(.tl_loading_flags(model$loadings))]
            strongest <- .tl_strongest_correlation(model$correlations)
            reliability <- .tl_reliability(model$scores)
            least <- which.min(reliability)
            c(if (!is.finite(f$rmsea)) txt("fit_none")
                else if (f$cfi >= 0.95 && f$rmsea <= 0.06) txt("fit_good") else txt("fit_poor"),
              if (length(flagged) == 0) txt("loadings_ok")
                else sprintf(txt("loadings_review"), private$.list(flagged)),
              if (length(strongest) == 0) txt("correlations_none")
                else sprintf(txt("correlations"), model$correlations$first[strongest],
                             model$correlations$second[strongest], model$correlations$r[strongest]),
              private$.interpretClassical(design, model),
              sprintf(txt("scores"), model$traits[least], reliability[least]),
              if (opposite) txt("normative") else txt("ipsative"))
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
                     caption = .tl_text(self, "plot", if (any(s$times > 1)) "map_linked" else "map")))
        },

        .matrixState = function(design) {
            list(statements = design$statements[c("statement", "trait")],
                 pairs = design$pairs[c("a", "b", "between")], traits = design$traits,
                 labels = list(comparison = .("Compared"), between = .("Between traits"),
                               within = .("Within one trait"),
                               caption = .tl_text(self, "plot", "matrix")))
        },

        # Draws the plot of `state` with `draw`, or nothing without state. The
        # explanation under the plot is cut into lines that fit its width.
        # ES: Dibuja el gráfico de `state` con `draw`, o nada si no hay estado. La
        # explicación bajo el gráfico se corta en líneas que caben en su ancho.
        .draw = function(image, draw) {
            if (is.null(image$state))
                return(FALSE)
            state <- image$state
            state$labels$caption <- .tl_wrap(state$labels$caption, image$width)
            print(draw(state))
            TRUE
        },

        .plotBlockMap = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_block_map(state, .tl_plot_series_palette(length(state$traits), theme))),

        .plotPairMatrix = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_pair_matrix(state, ggtheme, .tl_plot_series_palette(2, theme))),

        .plotLoadings = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_loadings(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotScores = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_scores(state, ggtheme, .tl_plot_series_palette(length(state$traits), theme))),

        .plotChoices = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_choices(state, ggtheme, .tl_plot_series_palette(2, theme))),

        .plotDesirability = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_desirability(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotCorrelations = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_correlations(state, ggtheme, .tl_plot_series_palette(2, theme))),

        .plotUtilities = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_utilities(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotResiduals = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_residuals(state, ggtheme, .tl_plot_series_palette(2, theme, type = "color"))),

        .plotBlockResiduals = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_block_residuals(state, ggtheme, .tl_plot_series_palette(2, theme))),

        .plotPrecision = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_precision(state, ggtheme, .tl_plot_series_palette(length(state$traits), theme))),

        .plotClassical = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_classical(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotContrast = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_contrast(state, ggtheme, .tl_plot_series_palette(2, theme))),

        .plotProfile = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_profile(state, ggtheme, .tl_plot_series_palette(2, theme)))
    )
)
