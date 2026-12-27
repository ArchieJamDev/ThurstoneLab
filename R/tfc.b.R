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
            if (!declared) {
                all <- vapply(r$items, function(item) item$name, character(1))
                private$.hide(setdiff(all, c("intro", "scoresOV", "classicalOV")))
                private$.fillIntro()
                return()
            }
            r$design$setVisible(TRUE)
            r$blockTable$setVisible(nrow(design$blocks) > 0)
            if (!usable)
                private$.hide(c("balance", "blockMap", "pairMatrix", "choices", "choicePlot",
                                "report", "reportCode"))

            private$.fillDesign(design)
            private$.fillBlocks(design)
            private$.layOutModel(design)
            if (usable) {
                private$.fillBalance(design)
                n_rows <- ceiling(length(design$usable) / ceiling(sqrt(length(design$usable) * 1.3)))
                r$blockMap$setSize(680, max(350, 150 * n_rows + 90))
                side <- max(440, 22 * nrow(design$statements) + 160)
                r$pairMatrix$setSize(side, side + 50)
                r$choicePlot$setSize(640, max(310, 17 * nrow(design$pairs) + 115))
            }
            if (usable && length(unlist(.tl_read_values(o$desirability))) > 0)
                private$.fillDesirability(design)
            else
                private$.hide(c("desirabilityTable", "desirabilityPlot"))
            if (usable && o$showChoices)
                for (i in seq_len(nrow(design$pairs)))
                    r$choices$addRow(rowKey = i, values = list(
                        block = design$pairs$block[i], first = design$pairs$a[i],
                        second = design$pairs$b[i]))
            private$.placeGuides(design)
        },

        # ---------------------------------------------------------------------
        # Guides: each one follows the table or plot that it explains. They are
        # placed before any data arrive, and again at the end of the run, when
        # some results may have been hidden.
        # ES: Guías: cada una sigue a la tabla o al gráfico que explica. Se colocan
        # antes de que lleguen los datos y otra vez al final de la ejecución,
        # cuando puede haberse ocultado algún resultado.
        # ---------------------------------------------------------------------
        .guides = c(design = "design", desirability = "desirabilityTable", choices = "choices",
                    fit = "fit", models = "modelsTable", correlations = "correlations",
                    loadings = "loadings", utilities = "utilities", thresholds = "thresholds",
                    scores = "scores", precision = "precisionTable", groups = "groupFit"),

        .plotGuides = c(blockMap = "map", pairMatrix = "matrix", desirabilityPlot = "desirability",
                        choicePlot = "choices", correlationPlot = "correlations",
                        loadingPlot = "loadings", utilityPlot = "utilities",
                        residualPlot = "residuals", blockResidualPlot = "block_residuals",
                        scorePlot = "scores", precisionPlot = "precision", curvePlot = "curve",
                        classicalPlot = "classical", contrastPlot = "contrast",
                        profilePlot = "profile", impactPlot = "impact", difPlot = "dif"),

        .placeGuides = function(design) {
            r <- self$results
            place <- function(name, of, content) {
                if (self$options$showGuides && r[[of]]$visible)
                    r[[name]]$setContent(content())
                else
                    r[[name]]$setVisible(FALSE)
            }
            for (key in names(private$.guides)) {
                name <- paste0(key, "Guide")
                place(name, private$.guides[[key]], function() .tl_help(self, key))
            }
            for (plot in names(private$.plotGuides)) {
                key <- private$.plotGuides[[plot]]
                if (key == "map" && any(design$statements$times > 1))
                    key <- "map_linked"
                if (key == "contrast" && .tl_directions(design)[["opposite"]] > 0)
                    key <- "contrast_mixed"
                place(paste0(plot, "Guide"), plot, function() .tl_plot_help(self, key))
            }
        },

        .hide = function(names) for (name in names) self$results[[name]]$setVisible(FALSE),

        # Shows an applied interpretation, or nothing when it is empty.
        # ES: Muestra una interpretación aplicada, o nada si está vacía.
        .say = function(name, parts) {
            content <- .tl_labeled(self, parts)
            self$results[[name]]$setContent(content)
            self$results[[name]]$setVisible(nzchar(content))
        },

        .run = function() {

            design <- private$.design
            if (nrow(design$statements) == 0)
                return()
            on.exit(private$.placeGuides(design))

            answers <- private$.readAnswers(design)
            checks <- private$.checkData(design, answers)
            private$.fillChoices(design, answers)
            model <- if (self$options$estimate && nrow(design$blocks) > 0)
                private$.model(design, answers)
            self$results$keySummary$setContent(private$.keySummary(design, answers, checks, model))

            if (length(design$usable) == 0)
                return()

            self$results$blockMap$setState(private$.mapState(design))
            self$results$pairMatrix$setState(private$.matrixState(design))
            private$.interpretDesign(design, answers)
            private$.decide(design, answers, checks, model)
            code <- .tl_design_code(design)
            partial <- isTRUE(model$partial)
            # A design above the limit has the code to estimate it in R.
            # ES: Un diseño por encima del tope tiene el código para estimarlo en R.
            estimated <- !partial && (!is.null(model$loadings) ||
                                          identical(model[["problem"]]$code, "too_large"))
            if (estimated)
                code <- paste(code, .tl_estimation_code(
                    self$options$estimator, private$.highest(), private$.format(),
                    if (private$.asText()) self$options$answers,
                    Filter(function(m) is.null(m$problem), model$others), model$held,
                    if (length(model$groups$comparisons) > 0)
                        list(name = self$options$group, n = length(model$groups$fits))),
                    sep = "\n\n")
            private$.fillMplus(design, answers, model)
            self$results$report$setContent(
                .tl_titled_paragraphs(self, list(what = .tl_text(
                    self, "report",
                    if (estimated) "estimation" else if (partial) "partial" else "intro"))))
            self$results$reportCode$setContent(code)
        },

        # ---------------------------------------------------------------------
        # The model for Mplus, as text. Only once the model has been estimated here,
        # so the design is known to be right.
        # ES: El modelo para Mplus, como texto. Solo cuando el modelo ya se estimó aquí,
        # para que se sepa que el diseño es correcto.
        # ---------------------------------------------------------------------
        .fillMplus = function(design, answers, model) {
            if (!self$options$showMplus || is.null(model$loadings))
                return()
            txt <- function(key) .tl_text(self, "mplus", key)
            input <- .tl_model_input(design, answers)
            text <- list(
                file = sprintf(txt("intro"), nrow(input$pairs)), start = txt("start"),
                numbers = sprintf(txt("legend"), paste(seq_along(input$statements), input$statements,
                                             sep = " = ", collapse = ", ")),
                care = if (length(model$held) > 0)
                    sprintf(txt("held"), private$.list(input$statements[model$held])),
                unknown = if (isTRUE(model$partial)) txt("missing"),
                answers = if (!isTRUE(model$partial)) txt("write"))
            self$results$mplus$setContent(
                .tl_titled_paragraphs(self, text))
            # The line of R goes first, as a comment of Mplus, so the block can be saved
            # whole as model.inp.
            # ES: La línea de R va primero, como comentario de Mplus, para poder guardar
            # el bloque entero como model.inp.
            self$results$mplusCode$setContent(paste0(
                if (!isTRUE(model$partial))
                    "! R: write.table(y, \"answers.dat\", row.names = FALSE, col.names = FALSE)\n\n",
                .tl_mplus_syntax(input$blocks, input$trait, input$direction,
                                 self$options$estimator)))
        },

        # ---------------------------------------------------------------------
        # Introduction, shown while no statement is declared.
        # ES: Introducción, visible mientras no se declara ninguna afirmación.
        # ---------------------------------------------------------------------
        .fillIntro = function() {
            txt <- function(key) .tl_text(self, "intro", key)
            self$results$intro$setContent(.tl_md_join(
                .tl_labeled(self, list(
                    traits = txt("step1"), direction = txt("step2"), generate = txt("step3")),
                    ordered = TRUE),
                .tl_titled_paragraphs(self, list(
                    by_boxes = txt("data"), as_text = txt("text"), estimation = txt("scope")))))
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
            table <- self$results$design
            add <- function(element, value) table$addRow(
                rowKey = element, values = list(element = element, value = as.integer(value)))
            add(.("Statements"), nrow(s))
            add(.("Reverse-keyed statements"), sum(s$direction < 0))
            add(.("Traits"), length(design$traits))
            add(.("Declared blocks"), nrow(design$blocks))
            add(.("Complete blocks"), length(design$usable))
            add(.("Comparisons"), nrow(design$pairs))
            add(.("Comparisons between traits"), sum(design$pairs$between))
            if (length(design$usable) > 1) {
                add(.("Linked groups of blocks"), design$n_groups)
                add(.("Extra blocks needed to link them all"), design$links_needed)
            }
            table$setNote("type", sprintf(.("Type of design: %s."), type))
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
                    statements = paste(.tl_keep(ifelse(is.na(b), "–", b)), collapse = ", "),
                    traits = paste(.tl_keep(ifelse(is.na(trait), "–", trait)), collapse = ", "),
                    between = if (usable) sum(pairs$between) else "",
                    opposite = if (usable) sum(pairs$between & pairs$opposite) else "",
                    status = status[[design$status[i]]],
                    ordered = "", tied = "", incomplete = "", impossible = "", circular = ""))
            }
            self$results$blockTable$setNote("opposite", .("Opposite direction counts the comparisons between traits that join a positive and a reverse-keyed statement."))
        },

        .fillBalance = function(design) {
            s <- design$statements
            for (name in design$traits)
                s$rivals <- gsub(name, .tl_keep(name), s$rivals, fixed = TRUE)
            for (i in seq_len(nrow(s)))
                self$results$balance$addRow(rowKey = s$statement[i], values = list(
                    statement = .tl_keep(s$statement[i]), trait = .tl_keep(s$trait[i]),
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
            counts <- do.call(rbind, counts)
            # Kinds of rows that no block has leave the table to the rest.
            # ES: Las clases de filas que ningún bloque tiene dejan la tabla al resto.
            none <- vapply(counts[c("tied", "incomplete", "impossible")], sum, 0) == 0
            for (name in names(none)[none])
                self$results$blockTable$getColumn(name)$setVisible(FALSE)
            if (all(none))
                self$results$blockTable$setNote("rows", .("No row has ties, missing answers or impossible values."))
            wrong <- answers$impossible[answers$impossible > 0]
            if (length(wrong) > 0)
                self$results$blockTable$setNote("impossible", .tl_fill(
                    .tl_text(self, "rows", "impossible"), count = as.integer(sum(wrong)),
                    from = as.integer(.tl_format_range(answers$format, design$size)[1]),
                    to = as.integer(.tl_format_range(answers$format, design$size)[2]),
                    columns = paste0(names(wrong), " (", wrong, ")", collapse = ", ")))
            counts
        },

        # A column is shown only if some row says something in it.
        # ES: Una columna solo se muestra si alguna fila dice algo en ella.
        .showIfAny = function(table, column) {
            table <- self$results[[table]]
            said <- vapply(table$getColumn(column)$cells, function(cell)
                any(nzchar(cell$value)), NA)
            table$getColumn(column)$setVisible(any(said))
        },

        .fillChoices = function(design, answers) {
            if (!self$options$showChoices || is.null(answers$status))
                return()
            found <- .tl_choices(design, answers)
            for (i in seq_len(nrow(found)))
                self$results$choices$setRow(rowNo = i, values = list(
                    n = found$n[i], p = if (is.na(found$p[i])) "" else found$p[i],
                    review = if (found$extreme[i]) .("Almost everyone agrees") else ""))
            private$.showIfAny("choices", "review")
            if (.tl_untold(answers$format, design$size) > 0)
                self$results$choices$setNote("partial", .tl_text(self, "choices", "partial"))
            self$results$choicePlot$setState(list(
                choices = found[!is.na(found$p), ],
                labels = list(x = .("Proportion that prefers the first statement"),
                              fine = .("Informative"), extreme = .("Almost everyone agrees"))))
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
                name <- function(at)
                    .tl_keep(sprintf("%s (%s)", p$statement[at], format(p$value[at])))
                r$desirabilityTable$addRow(rowKey = i, values = list(
                    block = found$range$block[i],
                    lowest = if (complete) name(which.min(p$value)) else "",
                    highest = if (complete) name(which.max(p$value)) else "",
                    range = if (complete) found$range$range[i] else "",
                    review = if (!complete)
                        sprintf(.("No value for %s"), private$.list(missing))
                        else if (found$range$wide[i]) .("Unbalanced") else ""))
            }
            private$.showIfAny("desirabilityTable", "review")
            unknown <- setdiff(names(read$values), design$statements$statement)
            if (length(c(read$unread, unknown)) > 0)
                r$desirabilityTable$setNote("unread", sprintf(
                    .("Lines that match no statement or have no number: %s."),
                    paste(c(read$unread, unknown), collapse = "; ")))
            r$desirabilityTable$setNote("source", sprintf(
                .("The values are the ones you entered; the module does not compute them. A block is unbalanced when its range is larger than %s."),
                format(self$options$desirabilityGap)))
            r$desirabilityPlot$setSize(640, max(300, 18 * nrow(found$points) + 115))
            points <- found$points[!is.na(found$points$value), ]
            points$trait <- design$statements$trait[match(points$statement, design$statements$statement)]
            r$desirabilityPlot$setState(list(
                points = points, wide = private$.wide, traits = design$traits,
                labels = list(x = .("Declared desirability"), y = .("Block"), trait = .("Trait"))))
        },

        .list = function(x) .tl_join(self, x),

        .keySummary = function(design, answers, checks, model = NULL) {
            txt <- function(key) .tl_text(self, "key", key)
            list_of <- private$.list
            s <- design$statements
            status <- design$status
            n_usable <- length(design$usable)

            findings <- if (n_usable == 0 && length(status) > 0)
                c(design = .tl_fill(txt("no_usable"), statements = nrow(s),
                                    traits = length(design$traits), blocks = length(status)))
            else if (n_usable == 0)
                c(design = .tl_fill(txt("no_blocks"), statements = nrow(s),
                                    traits = length(design$traits)))
            else c(
                design = .tl_fill(txt("size"), statements = sum(s$times > 0),
                                  traits = length(unique(s$trait[s$times > 0])), blocks = n_usable,
                                  size = design$size, comparisons = nrow(design$pairs)),
                linking = switch(design$type,
                    one = txt("type_one"),
                    linked = txt("type_linked"),
                    partial = .tl_fill(txt("type_partial"), groups = design$n_groups,
                                       links = design$links_needed),
                    unlinked = txt("type_unlinked")))

            warnings <- character(0)
            warn <- function(topic, key, items) if (length(items) > 0)
                warnings <<- c(warnings, .tl_about(topic, sprintf(txt(key), list_of(items))))
            warn("design", "unread", private$.unread)
            warn("blocks", "short", which(status %in% c("empty", "short")))
            if (any(status == "long"))
                warnings <- c(warnings, blocks = .tl_fill(txt("long"),
                                                          blocks = list_of(which(status == "long")),
                                                          size = design$size))
            if (private$.asText() && n_usable > 0) {
                if (length(self$options$answers) == 0)
                    warnings <- c(warnings, answers = sprintf(txt("no_columns"), .tl_format_width(
                        private$.format(), design$size) * nrow(design$blocks)))
                else if (!is.null(answers$expected))
                    warnings <- c(warnings, answers = .tl_fill(txt("columns"),
                                                               found = as.integer(answers$found),
                                                    expected = as.integer(answers$expected)))
            }
            warn("blocks", "repeated_block", which(status == "repeated"))
            declared <- function(b) b %in% s$statement
            warn("blocks", "undeclared", vapply(which(status == "undeclared"), function(i) {
                b <- design$blocks[i, ]
                paste0(i, " (", list_of(b[!declared(b)]), ")")
            }, character(1)))
            warn("blocks", "single", which(status == "single"))
            warn("statements", "repeated_trait", design$repeated)
            if (length(design$traits) == 1)
                warnings <- c(warnings, traits = txt("one_trait"))
            if (n_usable > 0) {
                warn("statements", "unused", s$statement[s$times == 0])
                warn("traits", "never", design$never)
                warn("answers", "ties", checks$block[which(checks$tied > 0)])
                if (any(checks$impossible > 0))
                    warnings <- c(warnings, answers = .tl_fill(
                        txt("impossible"), count = as.integer(sum(answers$impossible)),
                        blocks = list_of(checks$block[checks$impossible > 0])))
                warn("answers", "circular", checks$block[which(checks$circular > 0)])
                warn("answers", "no_ranks", checks$block[which(checks$ordered + checks$tied +
                                                        checks$impossible + checks$circular == 0)])
                warn("desirability", "wide", private$.wide)
                if (!is.null(answers$status)) {
                    agreed <- .tl_choices(design, answers)
                    agreed <- agreed[agreed$extreme, ]
                    warn("proportions", "extreme", paste(agreed$a, agreed$b, sep = " – "))
                }
                between <- design$pairs[design$pairs$between, , drop = FALSE]
                if (nrow(between) > 0 && !any(between$opposite))
                    warnings <- c(warnings, direction = txt("all_positive"))
            }

            if (!is.null(model)) {
                said <- private$.modelFindings(model)
                findings <- c(findings, said$findings)
                # With scores, what limits their use comes before the design.
                # ES: Con puntuaciones, lo que limita su uso va antes que el diseño.
                warnings <- if (is.null(model$scores)) c(warnings, said$warnings)
                    else c(private$.scoreLimits(model), said$warnings, warnings)
            }

            .tl_key_summary(self, findings, warnings)
        },

        # What limits the use of the scores most, for the first page.
        # ES: Lo que más limita el uso de las puntuaciones, para la primera página.
        .scoreLimits = function(model) {
            txt <- function(key) .tl_text(self, "key", key)
            dif <- private$.flaggedBlocks(model$groups)
            precise <- .tl_precise_scores(model)
            never <- precise$trait[is.na(precise$from)]
            c(groups = if (length(dif) > 0) sprintf(txt("dif_scores"), private$.list(dif)),
              precision = if (length(never) > 0) sprintf(txt("imprecise"), private$.list(never)))
        },

        # Blocks that work differently in some pair of groups.
        # ES: Bloques que funcionan distinto en alguna pareja de grupos.
        .flaggedBlocks = function(groups) sort(unique(private$.design$usable[
            unlist(lapply(groups$comparisons, `[[`, "flagged"))])),

        # Applied interpretation of the design: linking and direction.
        # ES: Interpretación aplicada del diseño: enlace y dirección.
        .interpretDesign = function(design, answers) {
            r <- self$results
            private$.say("designInterp", .tl_say_design(self, design, private$.asText()))

            choices <- if (!is.null(answers$status)) .tl_choices(design, answers)
            if (r$desirabilityTable$visible) {
                gap <- self$options$desirabilityGap
                # When the format leaves comparisons unknown, those that are known
                # are not a random part of the sample.
                # ES: Si el formato deja comparaciones sin conocer, las conocidas no
                # son una parte al azar de la muestra.
                whole <- !is.null(choices) && .tl_untold(answers$format, design$size) == 0
                private$.say("desirabilityInterp", .tl_say_desirability(
                    self, .tl_desirability(design, .tl_read_values(self$options$desirability)$values,
                                           gap), gap, if (whole) choices))
            }
            if (r$choices$visible && !is.null(choices))
                private$.say("choicesInterp", .tl_say_choices(self, choices))
        },

        # Suggested decision, from everything the analysis found.
        # ES: Decisión sugerida, a partir de todo lo que encontró el análisis.
        .decide = function(design, answers, checks, model) {
            txt <- function(key) .tl_text(self, "decision", key)
            # Ready only if every declared block can be used and fits the data.
            # ES: Listo solo si todo bloque declarado sirve y encaja con los
            # datos.
            to_fix <- c(setdiff(seq_along(design$status), design$usable),
                        checks$block[which(checks$tied > 0 | checks$impossible > 0 |
                                                       checks$ordered == 0)])
            content <- if (length(to_fix) > 0 && is.null(model$scores))
                .tl_labeled(self, list(todo = sprintf(txt("fix_first"),
                                                      private$.list(sort(unique(to_fix))))))
            else if (!is.null(model)) .tl_labeled(self, .tl_say_decision(
                self, model, design$usable, .tl_directions(design)[["opposite"]] > 0,
                private$.wide,
                !is.null(answers$status) && any(.tl_choices(design, answers)$extreme)))
            else if (!is.null(checks)) .tl_labeled(self, list(todo = txt("estimate")))
            else ""
            self$results$decision$setContent(content)
            self$results$decision$setVisible(nzchar(content))
        },

        # ---------------------------------------------------------------------
        # Rows of the model tables. They depend only on the declared design.
        # ES: Filas de las tablas del modelo. Solo dependen del diseño declarado.
        # ---------------------------------------------------------------------
        .layOutModel = function(design) {
            o <- self$options
            r <- self$results
            if (!o$estimate)
                return()
            if (nrow(design$blocks) == 0) {
                private$.hide(c("fit", private$.modelResults))
                return()
            }
            ready <- all(design$status == "ok") && length(design$traits) > 1 &&
                (private$.asText() || all(design$statements$times <= 1))
            if (!ready) {
                private$.hide(private$.modelResults)
                return()
            }
            others <- private$.wantedModels()

            s <- design$statements
            used <- unique(as.vector(t(design$blocks)))
            for (i in seq_along(used)) {
                at <- match(used[i], s$statement)
                r$loadings$addRow(rowKey = i, values = list(
                    block = which(rowSums(design$blocks == used[i]) > 0)[1],
                    statement = .tl_keep(used[i]), trait = .tl_keep(s$trait[at]),
                    direction = if (s$direction[at] < 0) .("Reverse") else .("Positive")))
            }
            for (i in seq_len(nrow(design$pairs)))
                r$thresholds$addRow(rowKey = i, values = list(block = design$pairs$block[i]))
            for (name in c("irt", others))
                r$modelsTable$addRow(rowKey = name, values = list(model = private$.modelName(name)))
            if (o$modelLmean)
                for (i in seq_along(used))
                    r$utilities$addRow(rowKey = i, values = list(
                        statement = .tl_keep(used[i]),
                        trait = .tl_keep(s$trait[match(used[i], s$statement)])))
            traits <- design$traits[design$traits %in% s$trait[s$times > 0]]
            for (trait in traits) {
                r$scores$addRow(rowKey = trait, values = list(trait = .tl_keep(trait)))
                r$precisionTable$addRow(rowKey = trait, values = list(trait = .tl_keep(trait)))
            }
            if (!is.null(o$group))
                private$.layOutGroups(design, traits)
            if (length(traits) > 1) {
                combos <- utils::combn(traits, 2)
                for (i in seq_len(ncol(combos)))
                    r$correlations$addRow(rowKey = i, values = list(
                        first = .tl_keep(combos[1, i]), second = .tl_keep(combos[2, i])))
            }
            level <- sprintf(.("%s%% confidence interval"), format(o$ciWidth))
            for (name in c("correlations", "loadings", "thresholds", "utilities", "impact"))
                for (column in c("lower", "upper"))
                    r[[name]]$getColumn(column)$setSuperTitle(level)
            r$loadingPlot$setSize(640, max(350, 19 * length(used) + 135))
            r$utilityPlot$setSize(640, max(350, 19 * length(used) + 135))
            high <- 65 + 230 * ceiling(length(traits) / 3)
            r$scorePlot$setSize(680, high)
            r$classicalPlot$setSize(680, high)
            side <- max(360, 70 * length(traits) + 160)
            r$correlationPlot$setSize(side + 60, side + 15)
            r$contrastPlot$setSize(640, max(240, 34 * choose(length(traits), 2) + 125))
            r$precisionPlot$setSize(640, max(260, 40 * length(traits) + 105))
            r$profilePlot$setSize(640, max(280, 46 * length(traits) + 115))
            r$blockResidualPlot$setSize(640, max(280, 22 * nrow(design$blocks) + 105))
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
                private$.hide(private$.modelResults)
                .tl_notice(self, "fit", .tl_text(self, "model", "no_answers"), before = TRUE)
                return(list(problem = list(code = "no_answers")))
            }
            state <- self$results$fit$state
            model <- state
            if (is.null(model)) {
                # Without sending the results, which do not change while it is estimated: it
                # is called hundreds of times.
                # ES: Sin enviar los resultados, que no cambian mientras se estima: se llama
                # cientos de veces.
                checkpoint <- function() private$.checkpoint(FALSE)
                input <- if (length(design$usable) > 0) .tl_model_input(design, answers)
                problem <- .tl_estimation_problem(
                    design, input, !private$.asText(),
                    .tl_limits[[if (isTRUE(input$partial)) "partial" else "comparisons"]])
                if (!is.null(problem))
                    model <- list(problem = problem)
                else {
                    private$.checkpoint()
                    model <- .tl_fit_model(input, self$options$estimator,
                                           self$options$ciWidth / 100, checkpoint)
                    checkpoint()
                    good <- !is.null(model$loadings) && length(model$problems) == 0
                    if (good && length(input$used) > .tl_limits$persons)
                        model$crowd <- length(input$used)
                    else if (good) {
                        model$scores <- .tl_scores(
                            input$y[input$used, , drop = FALSE], input$blocks, model$pars,
                            model$correlation, checkpoint)
                        if (any(design$statements$times > 1)) {
                            model$factor <- .tl_linked_factor(input, model$pars, model$correlation,
                                                              checkpoint)
                            model$scores$se <- sweep(model$scores$se, 2, model$factor, `*`)
                        }
                        model$curve <- .tl_precision_curve(input, model$pars, model$correlation,
                                                           model$factor, checkpoint = checkpoint)
                    }
                    model$covariance <- NULL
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
            if (!is.null(model$crowd))
                .tl_notice(self, "fit", private$.crowd(model), error = FALSE, before = TRUE)
            if (is.null(model$loadings)) {
                private$.hide(private$.modelResults)
                return(model)
            }
            private$.fillModel(design, model)
            if (is.null(model$scores)) {
                private$.hide(c("scores", "scorePlot", "precisionPlot", "precisionTable",
                                "curvePlot", "classicalPlot", "contrastPlot", "profilePlot"))
            } else
                private$.fillScores(design, model)
            model$others <- private$.fillOthers(design, answers, model)
            model$groups <- private$.fillGroups(design, answers, model)
            private$.interpretModel(design, model)
            private$.fillMethods(design, model)
            model
        },

        # Too many persons for the scores.
        # ES: Demasiadas personas para las puntuaciones.
        .crowd = function(model) .tl_fill(.tl_text(self, "model", "crowd"),
                                          n = as.integer(model$crowd),
                                          max = as.integer(.tl_limits$persons)),

        # Everything that needs an estimated model. Without one only the table of fit
        # stays, next to the notice that says why.
        # ES: Todo lo que necesita un modelo estimado. Sin él solo queda la tabla de
        # ajuste, junto al aviso que dice por qué.
        .modelResults = c(
            "correlations", "correlationPlot", "loadings", "loadingPlot", "modelsTable",
            "utilities", "utilityPlot", "thresholds", "residualPlot", "blockResidualPlot",
            "scores", "scorePlot", "precisionPlot", "precisionTable", "curvePlot",
            "classicalPlot", "contrastPlot", "profilePlot", "groupFit", "invariance", "impact",
            "impactPlot", "dif", "difPlot", "methods", "mplus", "mplusCode"),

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
                    comment = switch(.tl_verdict(name, one$fit, model$fit),
                        equivalent = .("The same model written in another way"),
                        worse = .("Fits worse"), better = .("Fits better"),
                        same = .("Fits as well"), .("Cannot be compared"))))
            }
            table$setNote("rule", .tl_text(self, "others", "rule"))

            if ("lmean" %in% wanted) {
                u <- done$lmean$utilities
                if (is.null(u))
                    private$.hide(c("utilities", "utilityPlot"))
                else
                    private$.fillUtilities(design, u, model$traits)
            }
            done[wanted]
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
            for (i in seq_len(nrow(u))) {
                r$utilities$setRow(rowNo = i, values = list(
                    group = scale[i], mean = u$mean[i], se = shown(u$se[i]),
                    lower = shown(u$lower[i]), upper = shown(u$upper[i])))
                if (u$reference[i])
                    r$utilities$addFootnote(rowNo = i, "mean", .("Fixed to set the scale"))
            }
            r$utilities$setNote("scale", .tl_text(self, "others", "utilities"))
            r$utilityPlot$setState(list(
                utilities = data.frame(u, scale = factor(scale, levels = unique(scale))),
                traits = traits,
                labels = list(x = .("Mean utility"), trait = .("Trait"))))
        },

        # ---------------------------------------------------------------------
        # What stopped the estimation or withholds the scores, or NULL.
        # ES: Lo que impidió la estimación o retiene las puntuaciones, o NULL.
        # ---------------------------------------------------------------------
        .modelProblem = function(model, unusable = "unusable") {
            txt <- function(key) .tl_text(self, "model", key)
            list_of <- private$.list
            # [[ ]]: with $, a missing `problem` would be read as `problems`.
            # ES: [[ ]]: con $, un `problem` ausente se leería como `problems`.
            if (!is.null(model[["problem"]])) {
                p <- model[["problem"]]
                return(switch(p$code,
                    one_trait = , pairs_two_traits = , too_small = , no_answers = txt(p$code),
                    small_group = sprintf(.tl_text(self, "groups", "small_group"), p$used),
                    too_large = .tl_fill(
                        txt(if (p$max == .tl_limits$partial) "too_large_partial" else "too_large"),
                        n = as.integer(p$n), max = as.integer(p$max)),
                    few_rows = .tl_fill(txt("few_rows"), used = p$used, total = p$total),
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
            sprintf(txt(unusable), paste(each, collapse = " "))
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
            if (isTRUE(model$partial)) {
                r$fit$setRefs(c(r$fit$getRefs(), "rubin_1987"))
                r$fit$setNote("partial", private$.imputed(model, "model"))
            }

            l <- model$loadings
            review <- c(contrary = .("Against its direction"), imprecise = .("Interval includes zero"),
                        low = .("Below .30"))
            flags <- .tl_loading_flags(l)
            for (i in seq_len(nrow(l)))
                r$loadings$setRow(rowNo = i, values = shown(list(
                    std = l$std[i], stdSe = l$std_se[i], lower = l$lower[i], upper = l$upper[i],
                    p = l$p[i], raw = l$loading[i],
                    review = if (nzchar(flags[i])) review[[flags[i]]] else "")))
            private$.showIfAny("loadings", "review")
            if (any(design$statements$times > 1))
                r$loadings$setNote("linked", .("Statements in several blocks are listed once, with their first block."))
            r$loadings$setNote("raw", .("Compare statements by the standardized loading: the raw one depends on the scale fixed in each block."))

            cor <- model$correlations
            for (i in seq_len(nrow(cor)))
                r$correlations$setRow(rowNo = i, values = shown(c(
                    lapply(cor[i, c("first", "second")], .tl_keep),
                    as.list(cor[i, c("r", "se", "lower", "upper", "p")]))))
            t <- model$thresholds
            for (i in seq_len(nrow(t)))
                r$thresholds$setRow(rowNo = i, values = shown(c(
                    lapply(t[i, c("first", "second")], .tl_keep),
                    as.list(t[i, c("preferred", "threshold", "se", "lower", "upper")]))))
            cl <- list(r = cor, traits = model$traits, labels = list(
                fill = "r"))
            r$correlationPlot$setState(cl)
            if (self$options$showResiduals)
                private$.residualStates(model)
            r$loadingPlot$setState(list(
                loadings = l[c("statement", "trait", "direction", "std", "lower", "upper")],
                traits = model$traits,
                labels = list(x = .("Standardized loading"), direction = .("Declared direction"),
                              positive = .("Positive"), reverse = .("Reverse"))))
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
                labels = list(x = .("Expected by the model"), y = .("Observed"))))
            r$blockResidualPlot$setState(list(
                blocks = .tl_block_residuals(res, block),
                labels = list(x = .("Root mean square residual"), y = .("Block"))))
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
            if (isTRUE(model$partial))
                r$scores$setNote("imputed", .tl_text(self, "model", "imputed_se"))
            left_out <- model$n_total - length(model$used)
            if (left_out > 0)
                r$scores$setNote("rows", .tl_fill(.tl_text(self, "model", "rows"),
                                                  out = left_out, total = model$n_total))
            r$scorePlot$setState(list(
                score = s$score, traits = model$traits, mean = colMeans(s$score, na.rm = TRUE),
                se = typical,
                labels = list(x = .("Score"), y = .("Persons"))))

            classical <- model$classical[model$used, , drop = FALSE]
            ipsative <- .tl_directions(design)[["opposite"]] == 0
            pairs <- .tl_trait_pairs(length(model$traits))
            r$classicalPlot$setState(list(
                classical = classical, score = s$score, traits = model$traits,
                labels = list(x = .("Classical score (points)"), y = .("Thurstonian score"))))
            r$contrastPlot$setState(list(
                pair = paste(model$traits[pairs[, 1]], model$traits[pairs[, 2]], sep = " – "),
                classical = suppressWarnings(stats::cor(classical))[pairs],
                model = model$correlation[pairs],
                labels = list(x = .("Correlation"), classical = .("Classical scores"),
                              model = .("Thurstonian model"))))
            r$precisionPlot$setState(list(
                traits = model$traits, reliability = as.vector(reliability), se = as.vector(typical),
                labels = list(x = .("Reliability"), se = .("Typical SE %.2f"))))
            private$.fillCurve(model)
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
        # Precision along each trait, only between the lowest and the highest score
        # of the sample: beyond them no one has that score.
        # ES: Precisión a lo largo de cada rasgo, solo entre la puntuación más baja
        # y la más alta de la muestra: más allá, nadie tiene esa puntuación.
        # ---------------------------------------------------------------------
        .fillCurve = function(model) {
            r <- self$results
            seen <- apply(model$scores$score, 2, range, na.rm = TRUE)
            curve <- model$curve
            at <- match(curve$trait, model$traits)
            curve <- curve[curve$level >= seen[1, at] & curve$level <= seen[2, at], ]
            for (trait in model$traits) {
                one <- curve[curve$trait == trait, ]
                values <- lapply(-2:2, function(level) {
                    se <- one$se[one$level == level]
                    if (length(se) == 0) "" else se
                })
                names(values) <- paste0("at", 1:5)
                good <- .tl_precise_range(one$level, one$se)
                r$precisionTable$setRow(rowKey = trait, values = c(values, list(
                    range = if (is.null(good)) .("At no score")
                        else .tl_fill(.("Between {low} and {high}"), low = format(good[1]),
                                      high = format(good[2])))))
            }
            r$precisionTable$setNote("reading", .tl_text(self, "model", "curve"))
            r$curvePlot$setState(list(
                curve = curve, traits = model$traits,
                labels = list(x = .("Score"), y = .("Standard error"), trait = .("Trait"))))
        },

        # ---------------------------------------------------------------------
        # Comparison between groups. The first level is the reference, and each
        # other level is compared with it.
        # ES: Comparación entre grupos. El primer nivel es la referencia y cada uno
        # de los demás se compara con ella.
        # ---------------------------------------------------------------------
        .groupLevels = function() {
            x <- self$data[[self$options$group]]
            if (is.null(x)) character(0) else levels(as.factor(x))
        },

        .groupResults = c("groupFit", "invariance", "impact", "impactPlot", "dif", "difPlot"),

        .pairName = function(level, reference) .tl_fill(.("{group} compared with {reference}"),
                                                        group = level, reference = reference),

        .layOutGroups = function(design, traits) {
            groups <- private$.groupLevels()
            if (length(groups) < 2 || length(groups) > 10) {
                private$.hide(private$.groupResults)
                return()
            }
            r <- self$results
            for (g in groups)
                r$groupFit$addRow(rowKey = g, values = list(group = g))
            for (g in groups[-1]) {
                pair <- private$.pairName(g, groups[1])
                r$invariance$addRow(rowKey = paste(g, "loadings"), values = list(
                    group = pair, level = .("Equal loadings")))
                r$invariance$addRow(rowKey = paste(g, "thresholds"), values = list(
                    group = pair, level = .("Equal thresholds")))
                for (trait in traits)
                    r$impact$addRow(rowKey = paste(g, trait), values = list(
                        group = pair, trait = .tl_keep(trait)))
                for (b in design$usable)
                    r$dif$addRow(rowKey = paste(g, b), values = list(group = pair, block = b))
            }
            # With two groups the pair goes in the title, not in every row.
            # ES: Con dos grupos la pareja va en el título, no en cada fila.
            if (length(groups) == 2) {
                titles <- list(invariance = .("Invariance between groups"),
                               impact = .("Differences between groups in the traits"),
                               dif = .("Blocks that work differently (DIF)"))
                for (name in names(titles)) {
                    r[[name]]$setTitle(sprintf("%s: %s", titles[[name]],
                                               private$.pairName(groups[2], groups[1])))
                    r[[name]]$getColumn("group")$setVisible(FALSE)
                }
            }
            n_pairs <- length(groups) - 1
            r$impactPlot$setSize(640, max(250, 34 * length(traits) * n_pairs + 125))
            r$difPlot$setSize(640, max(320, 17 * nrow(design$pairs) + 125))
        },

        # Estimates each group and compares it with the reference: list(fits,
        # comparisons, note: why a group is left out). Kept in the state of the
        # table of groups.
        # ES: Estima cada grupo y lo compara con la referencia. Se guarda en el
        # estado de la tabla de grupos.
        .compareGroups = function(design, answers, groups, model) {
            input <- .tl_model_input(design, answers)
            if (length(model$problems) == 0) {
                input$held <- model$held
                input$start <- c(model$pars[c("loading", "unique")],
                                 list(correlation = model$correlation))
            }
            of <- as.character(self$data[[self$options$group]])
            checkpoint <- function() private$.checkpoint(FALSE)
            out <- list(fits = list(), comparisons = list(),
                        without = sum(is.na(of[input$used])))
            values <- list()
            for (g in groups) {
                checkpoint()
                own <- input
                own$used <- input$used[of[input$used] %in% g]
                own$n_total <- length(own$used)
                fit <- list(n = length(own$used))
                if (fit$n < 200)
                    fit$problem <- list(code = "small_group", used = fit$n)
                else {
                    problem <- .tl_estimation_problem(design, own, !private$.asText())
                    fit <- if (is.null(problem))
                        .tl_fit_model(own, self$options$estimator, self$options$ciWidth / 100,
                                      checkpoint)
                    else list(n = fit$n, problem = problem)
                }
                problem <- private$.modelProblem(fit, "unusable_group")
                if (is.null(problem))
                    values[[g]] <- .tl_group_values(fit, own)
                # Unique variances kept above zero, by their origin: this group, or the
                # solution of all the persons.
                # ES: Varianzas únicas mantenidas por encima de cero, por su origen: este
                # grupo o la solución de todas las personas.
                out$fits[[g]] <- list(
                    n = length(own$used), fit = fit$fit, problem = problem,
                    held = input$statements[setdiff(fit$held, input$held)])
            }
            out$from_all <- !is.null(input$start)
            out$held <- input$statements[input$held]
            others <- if (!is.null(values[[groups[1]]]))
                values[intersect(groups[-1], names(values))]
            dif <- if (length(others) > 0)
                .tl_find_dif(values[[groups[1]]], others, input, checkpoint)
            for (g in names(others)) {
                checkpoint()
                out$comparisons[[g]] <- tryCatch(
                    .tl_compare_groups(values[[groups[1]]], others[[g]], input,
                                       self$options$ciWidth / 100, dif[[g]]),
                    error = function(e) {
                        out$fits[[g]]$problem <<- sprintf(
                            .tl_text(self, "groups", "failed"), conditionMessage(e))
                        NULL
                    })
            }
            out
        },

        .fillGroups = function(design, answers, model) {
            if (is.null(self$options$group))
                return(NULL)
            r <- self$results
            groups <- private$.groupLevels()
            reason <- if (isTRUE(model$partial)) "partial"
                else if (length(groups) < 2) "one_group"
                else if (length(groups) > 10) "many_groups"
                else if (length(groups) * nrow(design$pairs) > .tl_limits$grouped) "large_groups"
            if (!is.null(reason)) {
                private$.hide(private$.groupResults)
                .tl_notice(self, "groupFit", .tl_fill(
                    .tl_text(self, "groups", reason), n = nrow(design$pairs),
                    max = as.integer(.tl_limits$grouped %/% nrow(design$pairs)),
                    groups = length(groups)), before = TRUE)
                return(NULL)
            }
            found <- r$groupFit$state
            if (is.null(found)) {
                found <- private$.compareGroups(design, answers, groups, model)
                r$groupFit$setState(found)
            }
            shown <- function(v) if (length(v) == 1 && is.finite(v)) v else ""
            for (g in groups) {
                one <- found$fits[[g]]
                r$groupFit$setRow(rowKey = g, values = c(list(n = one$n), lapply(
                    stats::setNames(nm = c("chisq", "df", "p", "cfi", "rmsea")),
                    function(name) shown(one$fit[[name]]))))
                if (!is.null(one$problem))
                    .tl_notice(self, "groupFit", .tl_fill(.("Group {group}. {reason}"), group = g,
                                                          reason = one$problem),
                               before = TRUE)
            }
            r$groupFit$setNote("reference", sprintf(.tl_text(self, "groups", "reference"), groups[1]))
            if (found$without > 0)
                r$groupFit$setNote("without", sprintf(.tl_text(self, "groups", "without"),
                                                      found$without))
            for (g in groups) if (length(found$fits[[g]]$held) > 0)
                r$groupFit$setNote(paste("held", g), private$.groupHeld(found, g))
            if (length(found$held) > 0)
                r$groupFit$setNote("held", sprintf(.tl_text(self, "groups", "held_all"),
                                                   private$.list(found$held)))
            if (length(found$comparisons) == 0) {
                private$.hide(setdiff(private$.groupResults, "groupFit"))
                return(found)
            }
            for (g in names(found$comparisons))
                private$.fillComparison(g, found$comparisons[[g]], design)
            r$invariance$setNote("levels", .tl_text(self, "groups", "levels"))
            r$impact$setNote("scale", sprintf(.tl_text(self, "groups", "scale"), groups[1]))
            n_pairs <- length(found$comparisons)
            if (n_pairs > 1) for (name in c("invariance", "impact"))
                r[[name]]$setNote("pairs", sprintf(.tl_text(self, "groups", "pairs"), n_pairs))
            r$dif$setNote("size", .tl_text(self, "groups", "size"))
            private$.showIfAny("dif", "review")
            private$.groupPlots(found, groups, model)
            found$reference <- groups[1]
            found
        },

        .groupHeld = function(found, g)
            .tl_fill(.tl_text(self, "groups", "held"), group = g,
                     statements = private$.list(found$fits[[g]]$held)),

        .fillComparison = function(g, one, design) {
            r <- self$results
            for (i in 1:2)
                r$invariance$setRow(rowKey = paste(g, one$levels$level[i]), values = list(
                    chisq = one$levels$chisq[i], df = one$levels$df[i], p = one$levels$p[i],
                    result = if (one$levels$p[i] < 0.05) .("Rejected") else .("Not rejected")))
            for (i in seq_len(nrow(one$impact)))
                r$impact$setRow(rowKey = paste(g, one$impact$trait[i]), values = c(
                    as.list(one$impact[i, c("difference", "se", "lower", "upper", "p", "sd")]),
                    all = one$impact_all$difference[i]))
            if (one$too_many)
                r$impact$setNote(paste("many", g), sprintf(.tl_text(self, "groups", "too_many"), g))
            for (i in seq_len(nrow(one$blocks))) {
                b <- one$blocks[i, ]
                size <- one$size[one$size$block == b$block, ]
                top <- size[which.max(size$size), ]
                review <- if (!b$flagged) ""
                    else if (b$adj_loading < 0.05 && b$adj_threshold < 0.05)
                        .("Loadings and thresholds")
                    else if (b$adj_loading < 0.05) .("Loadings") else .("Thresholds")
                r$dif$setRow(rowKey = paste(g, design$usable[b$block]), values = list(
                    chisqLoading = b$chisq_loading, dfLoading = b$df_loading,
                    pLoading = b$adj_loading, chisqThreshold = b$chisq_threshold,
                    dfThreshold = b$df_threshold, pThreshold = b$adj_threshold,
                    comparison = .tl_keep(sprintf("%s > %s", top$first, top$second), 26),
                    size = top$size,
                    review = review))
            }
        },

        .groupPlots = function(found, groups, model) {
            r <- self$results
            names <- names(found$comparisons)
            stack <- function(part) do.call(rbind, lapply(names, function(g)
                data.frame(pair = private$.pairName(g, groups[1]), part(found$comparisons[[g]]),
                           stringsAsFactors = FALSE)))
            r$impactPlot$setState(list(
                impact = stack(function(one) one$impact[c("trait", "difference", "lower", "upper")]),
                traits = model$traits,
                labels = list(x = .("Difference in means"))))
            r$difPlot$setState(list(
                size = stack(function(one) data.frame(
                    one$size, flagged = one$size$block %in% one$flagged)),
                labels = list(x = .("Change in the probability of preferring the first statement"),
                              fine = .("Block without a clear difference"),
                              flagged = .("Block that works differently"))))
        },

        # Findings and warnings of the comparison, and its interpretation.
        # ES: Hallazgos y advertencias de la comparación, y su interpretación.
        .groupFindings = function(found) {
            txt <- function(key) .tl_text(self, "groups", key)
            lines <- function(part) unlist(lapply(names(found$comparisons), function(g)
                part(g, found$comparisons[[g]])))
            small <- names(which(vapply(found$fits, function(f) f$n < 500, logical(1))))
            list(
                findings = lines(function(g, one) {
                    pair <- private$.pairName(g, found$reference)
                    if (length(one$flagged) == 0) sprintf(txt("found_none"), pair)
                    else .tl_fill(txt("found_some"), groups = pair, n = length(one$flagged),
                                  blocks = nrow(one$blocks), which = private$.list(
                                     private$.design$usable[one$flagged]))
                }),
                warnings = c(
                    unlist(lapply(names(found$fits), function(g) {
                        problem <- found$fits[[g]]$problem
                        if (!is.null(problem)) .tl_fill(.("Group {group}. {reason}"), group = g,
                                                        reason = problem)
                    })),
                    unlist(lapply(names(found$fits), function(g)
                        if (is.null(found$fits[[g]]$problem) && length(found$fits[[g]]$held) > 0)
                            private$.groupHeld(found, g))),
                    if (length(found$comparisons) > 0 && length(found$held) > 0)
                        sprintf(txt("held_all"), private$.list(found$held)),
                    if (length(found$comparisons) > 0 && length(small) > 0)
                        sprintf(txt("small"), private$.list(small)),
                    lines(function(g, one) if (one$too_many) sprintf(txt("too_many"), g))))
        },

        # One interpretation per pair of groups, under the name of the pair.
        # ES: Una interpretación por pareja de grupos, con el nombre de la pareja.
        .interpretGroups = function(design, found) {
            pairs <- names(found$comparisons)
            if (length(pairs) == 0)
                return()
            show <- function(name, say) {
                self$results[[name]]$setVisible(TRUE)
                self$results[[name]]$setContent(paste(vapply(pairs, function(g) .tl_md_join(
                    if (length(pairs) > 1)
                        .tl_md_strong(private$.pairName(g, found$reference)),
                    .tl_labeled(self, say(g, found$comparisons[[g]]))),
                    character(1)), collapse = "\n\n"))
            }
            names_of <- function(g) list(pair = private$.pairName(g, found$reference), level = g,
                                         reference = found$reference)
            show("difInterp", function(g, one) .tl_say_dif(
                self, one, names_of(g), design$usable,
                min(found$fits[[g]]$n, found$fits[[found$reference]]$n)))
            show("impactInterp", function(g, one) .tl_say_impact(
                self, one, names_of(g)))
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
                private$.hide("profilePlot")
                .tl_notice(self, "profilePlot", sprintf(.tl_text(self, "model", "no_person"),
                                                        as.integer(person)), error = FALSE)
                return()
            }
            group <- apply(model$scores$score, 2, stats::quantile, c(0.05, 0.25, 0.5, 0.75, 0.95),
                           na.rm = TRUE)
            self$results$profilePlot$setState(list(
                traits = model$traits, score = model$scores$score[at, ], se = model$scores$se[at, ],
                group = unname(group),
                labels = list(title = sprintf(.("Row %d"), as.integer(person)), x = .("Score"))))
            below <- vapply(seq_along(model$traits), function(k) mean(
                model$scores$score[, k] < model$scores$score[at, k], na.rm = TRUE), numeric(1))
            private$.say("profileInterp", .tl_say_profile(
                self, person, model$traits, unname(model$scores$score[at, ]),
                unname(model$scores$se[at, ]), below))
        },

        # ---------------------------------------------------------------------
        # Methods paragraph, from the values of this run.
        # ES: Párrafo de métodos, con los valores de esta ejecución.
        # ---------------------------------------------------------------------
        .fillMethods = function(design, model) {
            if (length(model$problems) > 0) {
                private$.hide("methods")
                return()
            }
            txt <- function(key) .tl_text(self, "methods", key)
            version <- function(package) as.character(utils::packageVersion(package))
            f <- model$fit
            left_out <- model$n_total - length(model$used)
            self$results$methods$setContent(.tl_titled_paragraphs(self, list(
                instrument = c(
                    .tl_fill(txt("design"), persons = as.integer(model$n),
                             statements = nrow(model$loadings),
                            traits = length(model$traits), blocks = length(design$usable), size = design$size,
                             reversed = sum(model$loadings$direction < 0)),
                    txt(paste0("format_", private$.format())),
                    if (private$.format() == "ranks")
                        txt(if (private$.highest()) "coding_high" else "coding_low"),
                    if (any(design$statements$times > 1)) txt("linked"),
                    if (left_out > 0) sprintf(txt("excluded"), as.integer(left_out))),
                model = c(
                    .tl_fill(txt("model"), comparisons = nrow(model$thresholds),
                             estimator = self$options$estimator,
                             lavaan = version("lavaan"), thurmod = version("ThurMod")),
                    if (isTRUE(model$partial)) private$.imputed(model, "methods"),
                    if (isTRUE(model$partial)) .tl_fill(
                        txt("limits"), percent = .tl_num(100 * model$limited, 0))),
                fit = c(
                    if (is.finite(f$rmsea))
                        .tl_fill(txt(if (design$size > 2) "fit" else "fit_pairs"),
                                 df = as.integer(f$df), chisq = .tl_num(f$chisq, 2),
                                 p = if (f$p < 0.001) "< .001" else sprintf("= %.3f", f$p),
                                 cfi = .tl_num(f$cfi, 3), rmsea = .tl_num(f$rmsea, 3),
                                 lower = .tl_num(f$lower, 3), upper = .tl_num(f$upper, 3),
                                 srmr = .tl_num(f$srmr, 3)),
                    .tl_fill(txt("loadings"), min = .tl_num(min(abs(model$loadings$std)), 2),
                             max = .tl_num(max(abs(model$loadings$std)), 2))),
                scores = c(
                    if (is.null(model$scores)) .tl_fill(
                        txt("no_scores"), max = as.integer(.tl_limits$persons))
                    else sprintf(txt("scores"), private$.reliabilities(model)),
                    if (!is.null(model$factor)) txt("linked_se"),
                    if (isTRUE(model$partial)) txt("imputed_se"),
                    if (self$options$showPrecisionCurve && !is.null(model$curve)) txt("curve")),
                groups = if (length(model$groups$comparisons) > 0) c(
                    .tl_fill(txt("groups"),
                             groups = private$.list(c(model$groups$reference,
                                                      names(model$groups$comparisons))),
                             reference = model$groups$reference),
                    if (isTRUE(model$groups$from_all)) txt("groups_joint"),
                    if (length(model$groups$held) > 0)
                        sprintf(txt("groups_held"), private$.list(model$groups$held)),
                    if (length(model$groups$comparisons) > 1)
                        .tl_fill(txt("groups_pairs"), n = length(model$groups$comparisons))))))
        },

        # How many completions, and how many independent ones they are worth.
        # ES: Cuántas compleciones, y a cuántas independientes equivalen.
        .imputed = function(model, section)
            .tl_fill(.tl_text(self, section, "imputed"), n = model$imputations,
                     min = .tl_num(model$independent[1], 0),
                     max = .tl_num(model$independent[2], 0)),

        .reliabilities = function(model)
            private$.list(sprintf("%.2f (%s)", .tl_reliability(model$scores), model$traits)),

        .modelFindings = function(model) {
            txt <- function(key) .tl_text(self, "model", key)
            problem <- private$.modelProblem(model)
            if (is.null(model$loadings))
                return(list(warnings = .tl_about("estimation", problem)))
            groups <- if (!is.null(model$groups)) private$.groupFindings(model$groups)
            left_out <- model$n_total - length(model$used)
            per_parameter <- model$n / model$n_free
            list(
                findings = c(
                    fit = if (is.finite(model$fit$rmsea))
                        .tl_fill(txt("found"), persons = as.integer(model$n),
                                 cfi = sprintf("%.3f", model$fit$cfi),
                                 rmsea = sprintf("%.3f", model$fit$rmsea))
                    else sprintf(txt("found_nofit"), as.integer(model$n)),
                    unknown = if (isTRUE(model$partial)) private$.imputed(model, "model"),
                    scores = if (!is.null(model$scores))
                        sprintf(txt("found_scores"), private$.reliabilities(model)),
                    .tl_about("groups", groups$findings)),
                warnings = c(
                    .tl_about("estimation", problem),
                    scores = if (!is.null(model$crowd)) private$.crowd(model),
                    estimation = if (length(model$held) > 0)
                        sprintf(txt("held"), private$.list(model$loadings$statement[model$held])),
                    persons = if (left_out > 0) .tl_fill(txt("rows"), out = as.integer(left_out),
                                                         total = as.integer(model$n_total)),
                    persons = if (per_parameter < 5) sprintf(txt("sample"), per_parameter),
                    .tl_about("groups", groups$warnings)))
        },


        # ---------------------------------------------------------------------
        # Applied interpretation of each part of the model that is shown. The
        # texts are in R/interpretation-helpers.R. Without a usable solution
        # nothing is interpreted: the notice says what failed.
        # ES: Interpretación aplicada de cada parte del modelo que se muestra. Los
        # textos están en R/interpretation-helpers.R. Sin una solución utilizable
        # no se interpreta nada: el aviso dice qué falló.
        # ---------------------------------------------------------------------
        .interpretModel = function(design, model) {
            if (length(model$problems) > 0)
                return()
            r <- self$results
            o <- self$options
            directions <- .tl_directions(design)
            private$.say("fitInterp", .tl_say_fit(self, model))
            private$.say("correlationsInterp",
                         .tl_say_correlations(self, model$correlations))
            private$.say("loadingsInterp", .tl_say_loadings(
                self, model$loadings, if (!is.null(model$scores)) stats::setNames(
                    .tl_reliability(model$scores), model$traits)))
            if (o$showThresholds)
                private$.say("thresholdsInterp", .tl_say_thresholds(self, model$thresholds))
            if (o$showResiduals)
                private$.say("residualsInterp", .tl_say_residuals(
                    self, .tl_block_residuals(model$residuals, model$thresholds$block)))
            if (length(model$others) > 0) {
                wanted <- names(model$others)
                verdict <- vapply(wanted, function(name)
                    .tl_verdict(name, model$others[[name]]$fit, model$fit), character(1))
                labels <- vapply(wanted, private$.modelName, character(1))
                private$.say("modelsInterp", .tl_say_models(self, model, labels, verdict))
                if (!is.null(model$others$lmean$utilities))
                    private$.say("utilitiesInterp",
                                 .tl_say_utilities(self, design, model$others$lmean$utilities))
            }
            if (!is.null(model$scores)) {
                private$.say("scoresInterp",
                             .tl_say_scores(self, model, directions[["opposite"]] > 0))
                if (o$showPrecisionCurve)
                    private$.say("precisionInterp", .tl_say_curve(self, .tl_precise_scores(model)))
                if (o$showClassical || o$showContrast) {
                    pairs <- .tl_trait_pairs(length(model$traits))
                    classical <- suppressWarnings(
                        stats::cor(model$classical[model$used, , drop = FALSE]))
                    private$.say("classicalInterp", .tl_say_classical(
                        self, classical[pairs], model$correlation[pairs],
                        cbind(model$traits[pairs[, 1]], model$traits[pairs[, 2]]), directions))
                }
            }
            private$.interpretGroups(design, model$groups)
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
                     positive = .("Positive"), reverse = .("Reverse")))
        },

        .matrixState = function(design) {
            list(statements = design$statements[c("statement", "trait")],
                 pairs = design$pairs[c("a", "b", "between")], traits = design$traits,
                 labels = list(comparison = .("Compared"), between = .("Between traits"),
                               within = .("Within one trait")))
        },

        # Draws the plot of `state` with `draw`, or nothing without state.
        # ES: Dibuja el gráfico de `state` con `draw`, o nada si no hay estado.
        .draw = function(image, draw) {
            if (is.null(image$state))
                return(FALSE)
            print(draw(image$state))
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

        .plotCurve = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_curve(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotImpact = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_impact(state, ggtheme, .tl_plot_series_palette(2, theme, type = "color"))),

        .plotDif = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_dif(state, ggtheme, .tl_plot_series_palette(2, theme, type = "color"))),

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
