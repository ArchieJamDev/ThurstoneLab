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
# Simulation and Sample Size: planning a questionnaire before collecting data.
# ES: Simulación y tamaño muestral: planificar un cuestionario antes de recoger
# datos.
#
# Workflow: read or build the design, check that it can be simulated (.init), get the
# reliability that it can reach, simulate each sample size if asked, compare designs
# if asked, interpret (.run). There are no data: everything comes from simulated
# persons and is labeled as such.
# ES: Flujo: leer o construir el diseño, comprobar que se puede simular (.init),
# obtener la fiabilidad que puede alcanzar, simular cada tamaño de muestra si se pide,
# comparar diseños si se pide, interpretar (.run). No hay datos: todo sale de personas
# simuladas y así se indica.
#
# The slow parts keep their results in the state of their table, so a change in the
# targets or in what is shown does not simulate again.
# ES: Las partes lentas guardan sus resultados en el estado de su tabla, así que
# cambiar los objetivos o lo que se muestra no vuelve a simular.
# -----------------------------------------------------------------------------

tfplanClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "tfplanClass",
    inherit = tfplanBase,
    private = list(

        .one = NULL,
        .problem = NULL,
        .max_comparisons = 120,

        .txt = function(key) .tl_text(self, "plan", key),
        .list = function(x) .tl_join(self, x),
        .size = function() c(two = 2, three = 3, four = 4)[[self$options$blockSize]],
        .regular = function() self$options$declare == "regular",

        .assumed = function() {
            o <- self$options
            list(loadings = c(o$loadingLow, o$loadingHigh), r = o$traitR,
                 attraction = o$attraction, seed = o$seed)
        },

        # ---------------------------------------------------------------------
        # The design with its assumed parameters, or why there is none.
        # ES: El diseño con sus parámetros supuestos, o por qué no hay ninguno.
        # ---------------------------------------------------------------------
        .read = function() {
            o <- self$options
            size <- private$.size()
            assumed <- private$.assumed()
            if (o$loadingLow > o$loadingHigh)
                return(sprintf(private$.txt("bad_loadings"), format(o$loadingLow),
                               format(o$loadingHigh)))
            # Checked before anything is built, which could take long.
            # ES: Se comprueba antes de construir nada, que podría tardar.
            too_large <- function(n) sprintf(private$.txt("too_large"), as.integer(n),
                                             as.integer(private$.max_comparisons))
            if (private$.regular()) {
                n <- (o$nBlocks + o$links) * choose(size, 2)
                if (n > private$.max_comparisons)
                    return(too_large(n))
                text <- .tl_regular_design(o$nTraits, o$nBlocks, size, o$reversePct / 100,
                                           o$links)$text
            } else
                text <- o$designText
            if (!nzchar(trimws(text)))
                return(private$.txt("no_text"))
            read <- .tl_read_text(text)
            n_traits <- length(read$traits)
            if (n_traits > 1 && o$traitR <= -1 / (n_traits - 1))
                return(sprintf(private$.txt("bad_r"), n_traits, format(o$traitR),
                               -1 / (n_traits - 1)))
            one <- .tl_plan_text(text, size, assumed, .("Trait %d"))
            one$text <- text
            design <- one$design
            wrong <- which(design$status != "ok")
            if (length(wrong) > 0)
                return(sprintf(private$.txt("blocks"), private$.list(wrong), size))
            if (is.null(one$plan))
                return(private$.txt("no_text"))
            if (nrow(design$pairs) > private$.max_comparisons)
                return(too_large(nrow(design$pairs)))
            input <- one$plan$input
            input$used <- 1:1000
            input$n_total <- 1000
            input$y <- .tl_with_seed(assumed$seed, .tl_simulate(
                1000, input, one$plan$pars, one$plan$correlation)$y)
            colnames(input$y) <- paste0("i", input$pairs$first, "i", input$pairs$second)
            problem <- .tl_estimation_problem(design, input, FALSE)
            # An extreme comparison is a result of the simulation, not a design fault.
            # ES: Una comparación extrema es un resultado de la simulación, no un fallo
            # del diseño.
            if (!is.null(problem) && problem$code != "constant") {
                text <- private$.txt(problem$code)
                items <- problem$items
                if (length(items) > 6)
                    items <- c(items[1:5], "…")
                return(if (is.null(items)) text else sprintf(text, private$.list(items)))
            }
            private$.one <- one
            NULL
        },

        # Sample sizes written by the user: list(n, wrong, cut).
        # ES: Tamaños de muestra escritos por el usuario: list(n, wrong, cut).
        .sizes = function() {
            said <- trimws(unlist(strsplit(self$options$sizes, "[,;[:space:]]+")))
            said <- said[nzchar(said)]
            n <- suppressWarnings(as.numeric(said))
            good <- !is.na(n) & n == round(n) & n >= 50 & n <= 5000
            kept <- sort(unique(n[good]))
            list(n = kept[seq_len(min(6, length(kept)))], wrong = said[!good], cut = length(kept) > 6)
        },

        .init = function() {
            r <- self$results
            o <- self$options
            private$.problem <- private$.read()
            if (!is.null(private$.problem)) {
                private$.hide(vapply(r$items, function(item) item$name, character(1)))
                return()
            }
            one <- private$.one
            traits <- one$plan$input$traits
            sizes <- private$.sizes()$n
            s <- one$design$statements
            pairs <- one$design$pairs
            for (trait in traits) {
                own <- s$statement[s$trait == trait]
                met <- pairs$between & (pairs$a %in% own | pairs$b %in% own)
                r$design$addRow(rowKey = trait, values = list(
                    trait = .tl_keep(trait), statements = sum(s$trait == trait & s$times > 0),
                    reversed = sum(s$trait == trait & s$times > 0 & s$direction < 0),
                    between = sum(met), opposite = sum(met & pairs$opposite)))
                r$recovery$addRow(rowKey = trait, values = list(trait = .tl_keep(trait)))
            }
            for (n in sizes)
                r$sizesTable$addRow(rowKey = n, values = list(n = n))
            if (length(sizes) == 0)
                private$.hide(private$.sizeResults)
            else if (length(sizes) < 2)
                private$.hide("sizePlot")
            private$.placeGuides()
        },

        .hide = function(names) for (name in names) self$results[[name]]$setVisible(FALSE),

        .sizeResults = c("sizesTable", "sizePlot", "recovery", "recoveryPlot", "methods"),

        .guides = c(reachGuide = "design", sizesGuide = "sizesTable", recoveryGuide = "recovery",
                    designsGuide = "designs"),
        .plotGuides = c(sizePlot = "plan_sizes", recoveryPlot = "plan_recovery",
                        designPlot = "plan_designs"),

        # Help, placed as in the main analysis (.placeGuides() of tfc.b.R).
        # ES: Ayudas, colocadas como en el análisis principal.
        .placeGuides = function() {
            r <- self$results
            title <- function(item) self$options$translate(item$title)
            place <- function(name, of, content) {
                if (self$options$showGuides && r[[of]]$visible)
                    r[[name]]$setContent(content(title(r[[name]])))
                else
                    private$.hide(name)
            }
            for (name in names(private$.guides))
                place(name, private$.guides[[name]], function(title)
                    .tl_help(self, title, paste0("plan_", sub("Guide$", "", name))))
            for (plot in names(private$.plotGuides))
                place(paste0(plot, "Guide"), plot, function(title)
                    .tl_plot_help(self, title, private$.plotGuides[[plot]]))
        },

        .say = function(name, parts) {
            content <- .tl_applied(self, parts)
            self$results[[name]]$setContent(content)
            self$results[[name]]$setVisible(nzchar(content))
        },

        .run = function() {
            r <- self$results
            o <- self$options
            if (!is.null(private$.problem)) {
                .tl_notice(self, "keySummary", private$.problem, before = TRUE)
                return()
            }
            on.exit(private$.placeGuides())
            one <- private$.one
            private$.showText(one)
            reach <- private$.reach(one)
            sizes <- private$.simulate(one)
            advice <- private$.fillSizes(one, sizes)
            designs <- private$.compare(one)

            private$.keySummary(one, reach, sizes, advice, designs)
            decision <- .tl_labeled(self, .tl_text(self, "decision", "title"), .tl_say_plan(
                self, one$design, reach$reliability, o$reliabilityTarget, reach$needed, advice,
                length(sizes) > 0, private$.assumed()))
            r$decision$setContent(decision)
            private$.fillMethods(one, reach, sizes, advice)
            private$.fillCode(one, sizes, advice)
        },

        # The design in the lines that the main analysis reads.
        # ES: El diseño en las líneas que lee el análisis principal.
        .showText = function(one) {
            if (!self$options$showText || !private$.regular())
                return()
            self$results$text$setContent(.tl_titled_paragraphs(
                self, .("Design as text"), list(todo = private$.txt("paste"))))
            self$results$textCode$setContent(one$text)
        },

        # ---------------------------------------------------------------------
        # Reliability with known parameters, and the blocks for the target.
        # ES: Fiabilidad con parámetros conocidos, y los bloques para el objetivo.
        # ---------------------------------------------------------------------
        .reach = function(one) {
            o <- self$options
            table <- self$results$design
            checkpoint <- function() private$.checkpoint(FALSE)
            state <- table$state
            if (is.null(state))
                state <- list(reliability = .tl_plan_design(one$plan, o$seed, checkpoint = checkpoint),
                              needed = list())
            traits <- one$plan$input$traits
            regular <- private$.regular() && o$links == 0
            key <- format(o$reliabilityTarget)
            if (regular && !key %in% names(state$needed))
                state$needed[[key]] <- list(found = .tl_blocks_needed(
                    o$nTraits, o$nBlocks, private$.size(), o$reversePct / 100,
                    mean(state$reliability), o$reliabilityTarget, private$.assumed(), checkpoint))
            table$setState(state)
            for (k in seq_along(traits))
                table$setRow(rowKey = traits[k], values = list(
                    reliability = state$reliability[k], se = sqrt(1 - state$reliability[k])))
            table$setNote("source", sprintf(
                .("Reliability of the scores of 1000 simulated persons, with the assumed values; simulation error of about %.2f."),
                1.96 * mean(2 * sqrt(state$reliability) * (1 - state$reliability)) / sqrt(1000)))
            found <- list(reliability = stats::setNames(state$reliability, traits),
                          needed = if (regular) state$needed[[key]]$found)
            private$.say("reachInterp", .tl_say_reach(
                self, one$design, found$reliability, o$reliabilityTarget, found$needed, regular))
            found
        },

        # ---------------------------------------------------------------------
        # Every sample size, one after another. Each one is shown as soon as it is
        # ready, and the ones already simulated are not repeated.
        # ES: Todos los tamaños de muestra, uno tras otro. Cada uno se muestra en cuanto
        # está listo, y los ya simulados no se repiten.
        # ---------------------------------------------------------------------
        .simulate = function(one) {
            if (!self$options$simulate)
                return(list())
            wanted <- private$.sizes()$n
            table <- self$results$sizesTable
            done <- table$state
            if (is.null(done))
                done <- list()
            for (n in wanted) {
                key <- as.character(n)
                if (is.null(done[[key]])) {
                    done[[key]] <- .tl_plan_size(
                        one$plan, n, self$options$samples, self$options$seed,
                        function() private$.checkpoint(FALSE))
                    table$setState(done)
                    private$.fillSize(done[[key]])
                    private$.checkpoint()
                } else
                    private$.fillSize(done[[key]])
            }
            unname(done[as.character(wanted)])
        },

        .verdict = function(size) .tl_size_verdict(size, self$options$usableTarget / 100,
                                                   self$options$errorTarget),

        .fillSize = function(size) {
            known <- !is.null(size$error)
            shown <- function(value) if (known) value else ""
            self$results$sizesTable$setRow(rowKey = size$n, values = list(
                usable = 100 * size$usable / size$samples,
                errorL = shown(size$loading$error), coverL = shown(size$loading$coverage),
                errorR = shown(size$r$error), coverR = shown(size$r$coverage),
                real = shown(mean(size$trait$reliability)),
                reported = shown(mean(size$trait$reported)),
                verdict = private$.txt(paste0("v_", private$.verdict(size)))))
        },

        # Points that the percentage of usable solutions can be off, from the 95%
        # interval of the size with the widest one; NULL if every size was stopped. The
        # table and the key findings give this same figure.
        # ES: Puntos que puede errar el porcentaje de soluciones utilizables, según el
        # intervalo al 95 % del tamaño que lo tiene más ancho; NULL si se detuvieron todos
        # los tamaños. La tabla y los hallazgos clave dan esta misma cifra.
        .margin = function(sizes) {
            whole <- Filter(function(s) !s$stopped, sizes)
            if (length(whole) > 0)
                100 * max(vapply(whole, function(s)
                    max(abs(.tl_wilson(s$usable, s$samples) - s$usable / s$samples)), numeric(1)))
        },

        .fillSizes = function(one, sizes) {
            r <- self$results
            o <- self$options
            if (length(sizes) == 0) {
                private$.hide(private$.sizeResults)
                return(list(n = NA))
            }
            verdicts <- vapply(sizes, private$.verdict, character(1))
            advice <- .tl_size_advice(sizes, verdicts, o$errorTarget)
            r$sizesTable$setNote("rule", sprintf(
                .("Enough: at least %s%% of usable solutions, a typical error of %s or less in loadings and correlations, and a coverage of the loadings from .91 to .98. Borderline: the simulated samples are too few to tell."),
                format(o$usableTarget), format(o$errorTarget)))
            stopped <- vapply(sizes, `[[`, logical(1), "stopped")
            margin <- private$.margin(sizes)
            if (any(stopped))
                r$sizesTable$setNote("stopped", sprintf(private$.txt("stopped"), private$.list(
                    vapply(sizes[stopped], function(s) sprintf(private$.txt("stopped_one"),
                           as.integer(s$samples), as.integer(s$n)), character(1)))))
            if (!is.null(margin)) r$sizesTable$setNote("margin", sprintf(
                .("With %d samples of each size, the percentage of usable solutions can be off by up to %.0f points."),
                as.integer(o$samples), margin))
            for (size in sizes) if (is.null(size$error))
                r$sizesTable$setNote(paste("few", size$n), sprintf(
                    private$.txt("few_usable"), as.integer(size$n), as.integer(size$usable),
                    as.integer(size$samples)))
            held <- Filter(function(s) s$held > 0, sizes)
            if (length(held) > 0)
                r$sizesTable$setNote("held", sprintf(private$.txt("held"), private$.list(vapply(
                    held, function(s) sprintf(private$.txt("held_one"), s$held, s$usable,
                                              as.integer(s$n)), character(1)))))
            private$.say("sizesInterp", .tl_say_sizes(self, sizes, verdicts, advice, o$errorTarget))

            known <- Filter(function(s) !is.null(s$error), sizes)
            if (length(known) == 0) {
                private$.hide(c("sizePlot", "recovery", "recoveryPlot"))
                return(advice)
            }
            if (length(known) < 2)
                private$.hide("sizePlot")
            else
                r$sizePlot$setState(private$.sizeState(known))

            # Recovery with the size advised, or with the largest one.
            # ES: Recuperación con el tamaño aconsejado, o con el mayor.
            at <- match(advice$n, vapply(known, `[[`, numeric(1), "n"))
            chosen <- known[[if (is.na(at)) length(known) else at]]
            for (i in seq_len(nrow(chosen$trait))) {
                t <- chosen$trait[i, ]
                r$recovery$setRow(rowKey = t$trait, values = list(
                    bias = 100 * t$bias, error = t$error, coverage = t$coverage,
                    real = t$reliability, reported = t$reported))
            }
            r$recovery$setNote("n", sprintf(.("Samples of %d persons."), as.integer(chosen$n)))
            private$.say("recoveryInterp", .tl_say_recovery(self, chosen))
            r$recoveryPlot$setState(list(
                statement = chosen$statement, traits = one$plan$input$traits,
                labels = list(x = .("Assumed loading"), y = sprintf(
                    .("Estimated loading (%d persons)"), as.integer(chosen$n)), trait = .("Trait"))))
            advice
        },

        .sizeState = function(known) {
            panels <- c(.("Typical error"), .("Reliability of the scores"))
            line <- function(name, panel, value) data.frame(
                n = vapply(known, `[[`, numeric(1), "n"), line = name, panel = panels[panel],
                value = vapply(known, value, numeric(1)), stringsAsFactors = FALSE)
            list(lines = rbind(
                    line(.("Loadings"), 1, function(s) s$loading$error),
                    line(.("Correlations between traits"), 1, function(s) s$r$error),
                    line(.("Real reliability"), 2, function(s) mean(s$trait$reliability)),
                    line(.("Reported reliability"), 2, function(s) mean(s$trait$reported))),
                 panels = panels,
                 targets = c(self$options$errorTarget, self$options$reliabilityTarget),
                 labels = list(x = .("Persons")))
        },

        # ---------------------------------------------------------------------
        # Comparison of designs with the same number of statements.
        # ES: Comparación de diseños con el mismo número de afirmaciones.
        # ---------------------------------------------------------------------
        .compare = function(one) {
            o <- self$options
            if (!o$compare)
                return(NULL)
            table <- self$results$designs
            s <- one$design$statements
            s <- s[s$times > 0, ]
            seconds <- c(o$seconds2, o$seconds3, o$seconds4)
            d <- table$state
            if (is.null(d)) {
                d <- .tl_compare_designs(
                    length(one$plan$input$traits), nrow(s), mean(s$direction < 0),
                    private$.assumed(), seconds, if (!private$.regular()) one,
                    function() private$.checkpoint(FALSE))
                table$setState(d)
            }
            names <- vapply(seq_len(nrow(d)), function(i) sprintf(
                if (d$own[i]) .("Your design (%d blocks of %d)")
                else if (d$linked[i]) .("%d blocks of %d, linked") else .("%d blocks of %d"),
                as.integer(d$blocks[i]), as.integer(d$size[i])), character(1))
            d$name <- names
            d$needed <- d$minutes * .tl_longer(d$reliability, o$reliabilityTarget)
            for (i in seq_len(nrow(d)))
                table$addRow(rowKey = i, values = as.list(
                    d[i, c("name", "comparisons", "reliability", "lowest", "minutes", "needed")]))
            table$setNote("time", sprintf(
                .("Minutes with %s, %s and %s seconds per block of two, three and four. They are the values declared in the panel, not a result."),
                format(seconds[1]), format(seconds[2]), format(seconds[3])))
            private$.say("designsInterp", .tl_say_designs(
                self, d, o$reliabilityTarget, seconds, nrow(s)))
            kinds <- c(.("Unlinked blocks"), .("Linked blocks"), .("Your design"))
            self$results$designPlot$setState(list(
                designs = data.frame(d[c("minutes", "reliability")],
                                     name = ifelse(d$own, "", sprintf("%d × %d", as.integer(d$blocks),
                                                                      as.integer(d$size))),
                                     kind = kinds[ifelse(d$own, 3, ifelse(d$linked, 2, 1))],
                                     stringsAsFactors = FALSE),
                kinds = kinds, target = o$reliabilityTarget,
                labels = list(x = .("Minutes to answer"), y = .("Average reliability"))))
            d
        },

        .keySummary = function(one, reach, sizes, advice, designs) {
            o <- self$options
            if (!o$showKeySummary)
                return()
            txt <- private$.txt
            d <- one$design
            opposite <- .tl_directions(d)[["opposite"]]
            written <- private$.sizes()
            findings <- c(
                design = sprintf(txt("size"), length(one$plan$std), length(one$plan$input$traits),
                        nrow(d$blocks), d$size, nrow(d$pairs), opposite),
                reliability = sprintf(txt("reach"), mean(reach$reliability), o$reliabilityTarget),
                sample = if (length(sizes) > 0) {
                    if (is.na(advice$n)) txt("advice_none")
                    else sprintf(txt(if (length(sizes) == 1) "advice_only" else "advice"),
                                 as.integer(advice$n))
                },
                blocks = if (!is.null(designs)) sprintf(txt("best"), designs$name[which.min(designs$needed)]))
            warnings <- c(
                simulation = txt("synthetic"),
                design = if (length(one$unread) > 0) sprintf(txt("unread"), private$.list(one$unread)),
                sample = if (o$simulate && length(written$wrong) > 0)
                    sprintf(txt("bad_sizes"), private$.list(written$wrong)),
                sample = if (o$simulate && written$cut) sprintf(txt("many_sizes"), length(written$n)),
                sample = if (length(sizes) == 0) txt("not_run"),
                simulation = if (length(sizes) > 0 && o$samples < 100 &&
                                 !is.null(private$.margin(sizes)))
                    sprintf(txt("small_steps"), as.integer(o$samples), private$.margin(sizes)),
                direction = if (opposite == 0) txt("all_same"))
            heading <- function(text) paste0(
                "<p style=\"margin: 0.65em 0 0.20em 0; font-weight: bold;\">",
                .tl_html_escape(text), "</p>")
            self$results$keySummary$setContent(.tl_html_block(
                .tl_text(self, "key", "title"), raw = TRUE, text = c(
                    heading(.tl_text(self, "key", "h_findings")),
                        .tl_html_list(.tl_titled(self, findings), escape = FALSE),
                    heading(.tl_text(self, "key", "h_warnings")),
                        .tl_html_list(.tl_titled(self, warnings), escape = FALSE))))
        },

        .fillMethods = function(one, reach, sizes, advice) {
            o <- self$options
            if (!o$showMethods || length(sizes) == 0)
                return()
            txt <- function(key) .tl_text(self, "plan_methods", key)
            d <- one$design
            self$results$methods$setContent(.tl_titled_paragraphs(self, .("Methods paragraph"), list(
                design = sprintf(txt("design"), length(one$plan$std), length(one$plan$input$traits),
                                 nrow(d$blocks), d$size, sum(one$plan$input$direction < 0)),
                assumed = sprintf(txt("assumed"), o$loadingLow, o$loadingHigh, format(o$traitR),
                                  format(-o$attraction), format(o$attraction)),
                simulation = c(
                    sprintf(txt("samples"), private$.list(vapply(
                        sizes, function(s) format(s$n), character(1))), as.integer(o$samples),
                        as.integer(o$seed)),
                    if (any(vapply(sizes, `[[`, logical(1), "stopped"))) txt("stopped")),
                rule = c(
                    sprintf(txt("rule"), format(o$usableTarget), format(o$errorTarget)),
                    if (is.na(advice$n)) txt("not_found")
                    else sprintf(txt(if (length(sizes) == 1) "found_only" else "found"),
                                 as.integer(advice$n))),
                reliability = sprintf(txt("reach"), mean(reach$reliability)))))
        },

        # One simulated sample and its estimation, as R code.
        # ES: Una muestra simulada y su estimación, como código R.
        .fillCode = function(one, sizes, advice) {
            if (!self$options$showReport)
                return()
            n <- if (!is.na(advice$n)) advice$n
                else if (length(sizes) > 0) sizes[[length(sizes)]]$n else 500
            made <- .tl_plan_code(one$plan, one$design, n, self$options$seed)
            self$results$report$setContent(.tl_titled_paragraphs(
                self, .("Equivalent R code"), list(what = .tl_text(self, "plan_methods", "code"))))
            self$results$reportCode$setContent(
                paste(.tl_design_code(one$design), made$code,
                      .tl_estimation_code("ULSMV", columns = made$columns), sep = "\n\n"))
        },

        .draw = function(image, draw) {
            if (is.null(image$state))
                return(FALSE)
            print(draw(image$state))
            TRUE
        },

        .plotSizes = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_sizes(state, ggtheme, .tl_plot_series_palette(4, theme, type = "color"))),

        .plotRecovery = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_recovery(state, ggtheme, .tl_plot_series_palette(
                length(state$traits), theme, type = "color"))),

        .plotDesigns = function(image, ggtheme, theme, ...) private$.draw(image, function(state)
            .tl_plot_designs(state, ggtheme, .tl_plot_series_palette(3, theme, type = "color")))
    )
)
