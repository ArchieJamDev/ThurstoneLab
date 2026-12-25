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
            private$.layOutModel(design)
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
            model <- if (self$options$estimate && nrow(design$blocks) > 0) private$.model(design)
            self$results$keySummary$setContent(private$.keySummary(design, checks, model))
            self$results$designGuide$setContent(
                .tl_html_block(.("Reading the design"), .tl_text(self, "guide", "design")))

            if (length(design$usable) == 0)
                return()

            self$results$blockMap$setState(private$.mapState(design))
            self$results$pairMatrix$setState(private$.matrixState(design))
            private$.interpret(design, checks, model)
            code <- .tl_design_code(design)
            if (!is.null(model$loadings))
                code <- paste(code, .tl_estimation_code(
                    self$options$estimator, self$options$rankOrder == "highest"), sep = "\n\n")
            self$results$report$setContent(paste0(
                .tl_html_block(NULL, .tl_text(self, "report",
                    if (is.null(model$loadings)) "intro" else "estimation")),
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

        .keySummary = function(design, checks, model = NULL) {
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

        .interpret = function(design, checks, model = NULL) {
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
                else if (!self$options$estimate) txt("next_step"),
                if (length(model$loadings) > 0 && length(model$problems) == 0)
                    private$.interpretModel(model, any(between$opposite)))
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
            ready <- all(design$status == "ok") && all(design$statements$times <= 1) &&
                length(design$traits) > 1
            r$modelGuide$setVisible(ready && o$showGuides)
            for (name in c("correlations", "loadings", "scores"))
                r[[name]]$setVisible(ready)
            r$loadingPlot$setVisible(ready && o$showLoadingPlot)
            r$thresholds$setVisible(ready && o$showThresholds)
            r$scorePlot$setVisible(ready && o$showScorePlot)
            r$methods$setVisible(ready && o$showMethods)
            if (!ready)
                return()

            s <- design$statements
            used <- as.vector(t(design$blocks))
            for (i in seq_along(used)) {
                at <- match(used[i], s$statement)
                r$loadings$addRow(rowKey = i, values = list(
                    block = (i - 1) %/% 3 + 1, statement = used[i], trait = s$trait[at],
                    direction = if (s$direction[at] < 0) .("Reverse") else .("Positive")))
            }
            for (i in seq_len(nrow(design$pairs)))
                r$thresholds$addRow(rowKey = i, values = list(
                    block = design$pairs$block[i], first = design$pairs$a[i],
                    second = design$pairs$b[i]))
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
            for (name in c("correlations", "loadings", "thresholds"))
                for (column in c("lower", "upper"))
                    r[[name]]$getColumn(column)$setSuperTitle(level)
            r$loadingPlot$setSize(640, max(300, 19 * length(used) + 130))
            r$scorePlot$setSize(680, 60 + 230 * ceiling(length(traits) / 3))
        },

        # ---------------------------------------------------------------------
        # Estimates and scores once, and keeps the tables in the state of the fit
        # table, so changing what is shown does not estimate again.
        # ES: Estima y puntúa una vez, y guarda las tablas en el estado de la
        # tabla de ajuste, para que cambiar lo que se muestra no estime de nuevo.
        # ---------------------------------------------------------------------
        .model = function(design) {
            model <- self$results$fit$state
            if (is.null(model)) {
                input <- .tl_model_input(design, self$data,
                                         self$options$rankOrder == "highest")
                problem <- .tl_estimation_problem(design, input)
                if (!is.null(problem))
                    model <- list(problem = problem)
                else {
                    private$.checkpoint()
                    model <- .tl_fit_model(input, self$options$estimator,
                                           self$options$ciWidth / 100)
                    private$.checkpoint()
                    if (!is.null(model$loadings) && length(model$problems) == 0)
                        model$scores <- .tl_scores(
                            input$ranks[input$used, , drop = FALSE], model$pars,
                            model$correlation, function() private$.checkpoint())
                }
                model$traits <- input$traits
                model$used <- input$used
                model$n_total <- input$n_total
                self$results$fit$setState(model)
            }

            problem <- private$.modelProblem(model)
            if (!is.null(problem))
                .tl_notice(self, "fit", problem, before = TRUE)
            if (is.null(model$loadings)) {
                for (name in c("modelGuide", "correlations", "loadings", "loadingPlot",
                               "thresholds", "scores", "scorePlot", "methods"))
                    self$results[[name]]$setVisible(FALSE)
                return(model)
            }
            private$.fillModel(model)
            if (is.null(model$scores)) {
                self$results$scores$setVisible(FALSE)
                self$results$scorePlot$setVisible(FALSE)
            } else
                private$.fillScores(model)
            private$.fillMethods(design, model)
            model
        },

        # ---------------------------------------------------------------------
        # What stopped the estimation or withholds the scores, or NULL.
        # ES: Lo que impidió la estimación o retiene las puntuaciones, o NULL.
        # ---------------------------------------------------------------------
        .modelProblem = function(model) {
            txt <- function(key) .tl_text(self, "model", key)
            list_of <- function(x) paste(x, collapse = ", ")
            # [[ ]]: with $, a missing `problem` would be read as `problems`.
            # ES: [[ ]]: con $, un `problem` ausente se leería como `problems`.
            if (!is.null(model[["problem"]])) {
                p <- model[["problem"]]
                return(switch(p$code,
                    one_trait = txt("one_trait"),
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

        .fillModel = function(model) {
            r <- self$results
            # Values that do not exist stay empty, never NaN.
            # ES: Los valores que no existen quedan vacíos, nunca NaN.
            shown <- function(x) lapply(x, function(v)
                if (is.numeric(v) && !is.finite(v)) "" else v)

            f <- model$fit
            r$fit$setRow(rowNo = 1, values = shown(c(as.list(f), n = model$n, free = model$n_free)))
            r$fit$setNote("corrected", .("df, p, CFI and RMSEA are corrected for the redundant comparisons."))

            l <- model$loadings
            review <- c(contrary = .("Against its direction"), imprecise = .("Interval includes zero"),
                        low = .("Below .30"))
            flags <- .tl_loading_flags(l)
            for (i in seq_len(nrow(l)))
                r$loadings$setRow(rowNo = i, values = shown(list(
                    std = l$std[i], stdSe = l$std_se[i], lower = l$lower[i], upper = l$upper[i],
                    p = l$p[i], raw = l$loading[i],
                    review = if (nzchar(flags[i])) review[[flags[i]]] else "")))
            r$loadings$setNote("raw", .("Compare statements by the standardized loading: the raw one depends on the scale fixed in each block."))

            cor <- model$correlations
            for (i in seq_len(nrow(cor)))
                r$correlations$setRow(rowNo = i, values = shown(
                    as.list(cor[i, c("first", "second", "r", "se", "lower", "upper", "p")])))
            t <- model$thresholds
            for (i in seq_len(nrow(t)))
                r$thresholds$setRow(rowNo = i, values = shown(
                    as.list(t[i, c("preferred", "threshold", "se", "lower", "upper")])))
            r$loadingPlot$setState(list(
                loadings = l[c("statement", "trait", "direction", "std", "lower", "upper")],
                traits = model$traits,
                labels = list(x = .("Standardized loading"), direction = .("Declared direction"),
                              positive = .("Positive"), reverse = .("Reverse"),
                              caption = .("Expected: positive statements right of zero, reverse-keyed left."))))
            r$modelGuide$setContent(.tl_html_block(
                .tl_text(self, "model", "guide_title"),
                c(.tl_text(self, "model", "guide_fit"), .tl_text(self, "model", "guide_loadings"),
                  .tl_text(self, "model", "guide_scores"))))
        },

        .fillScores = function(model) {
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
            r$scores$setNote("coding", .tl_text(self, "model",
                if (self$options$rankOrder == "highest") "coding_high" else "coding_low"))
            left_out <- model$n_total - length(model$used)
            if (left_out > 0)
                r$scores$setNote("rows", sprintf(.tl_text(self, "model", "rows"),
                                                 left_out, model$n_total))
            r$scorePlot$setState(list(
                score = s$score, traits = model$traits, mean = colMeans(s$score, na.rm = TRUE),
                se = typical,
                labels = list(x = .("Score"), y = .("Persons"),
                              caption = .("Shaded: one typical standard error to each side of the mean."))))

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
                        length(model$traits), length(design$usable),
                        sum(model$loadings$direction < 0)),
                txt(if (self$options$rankOrder == "highest") "coding_high" else "coding_low"),
                if (left_out > 0) sprintf(txt("excluded"), as.integer(left_out)),
                sprintf(txt("model"), nrow(model$thresholds), self$options$estimator,
                        version("lavaan"), version("ThurMod")),
                if (is.finite(f$rmsea))
                    sprintf(txt("fit"), as.integer(f$df), f$chisq,
                            if (f$p < 0.001) "< .001" else sprintf("= %.3f", f$p),
                            f$cfi, f$rmsea, f$lower, f$upper, f$srmr),
                sprintf(txt("loadings"), min(abs(model$loadings$std)), max(abs(model$loadings$std))),
                sprintf(txt("scores"), private$.reliabilities(model)))))
        },

        .reliabilities = function(model)
            paste(sprintf("%.2f (%s)", .tl_reliability(model$scores), model$traits), collapse = ", "),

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
                    if (!is.null(model$scores))
                        sprintf(txt("found_scores"), private$.reliabilities(model))),
                warnings = c(
                    problem,
                    if (left_out > 0) sprintf(txt("rows"), as.integer(left_out),
                                              as.integer(model$n_total)),
                    if (per_parameter < 5) sprintf(txt("sample"), per_parameter)))
        },

        .interpretModel = function(model, opposite) {
            txt <- function(key) .tl_text(self, "interp", key)
            f <- model$fit
            flagged <- model$loadings$statement[nzchar(.tl_loading_flags(model$loadings))]
            strongest <- .tl_strongest_correlation(model$correlations)
            reliability <- .tl_reliability(model$scores)
            least <- which.min(reliability)
            c(if (!is.finite(f$rmsea)) txt("fit_none")
                else if (f$cfi >= 0.95 && f$rmsea <= 0.06) txt("fit_good") else txt("fit_poor"),
              if (length(flagged) == 0) txt("loadings_ok")
                else sprintf(txt("loadings_review"), paste(flagged, collapse = ", ")),
              if (length(strongest) == 0) txt("correlations_none")
                else sprintf(txt("correlations"), model$correlations$first[strongest],
                             model$correlations$second[strongest], model$correlations$r[strongest]),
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
        },

        .plotLoadings = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)
            print(.tl_plot_loadings(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color")))
            TRUE
        },

        .plotScores = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)
            print(.tl_plot_scores(state, ggtheme,
                                  .tl_plot_series_palette(length(state$traits), theme)))
            TRUE
        }
    )
)
