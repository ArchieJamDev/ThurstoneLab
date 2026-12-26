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
# Simulation and sample size (tfplan), and the syntax for Mplus.
# ES: Simulación y tamaño muestral (tfplan), y la sintaxis de Mplus.
# -----------------------------------------------------------------------------

inner <- function(name) getFromNamespace(name, "ThurstoneLab")
assumed <- list(loadings = c(0.45, 0.85), r = 0.2, attraction = 0.6, seed = 7)
planOf <- function(text, size) inner(".tl_plan_text")(text, size, assumed)$plan
quickPlan <- function(...) ThurstoneLab::tfplan(...)

test_that("a regular design is balanced and valid", {
    for (case in list(c(3, 10, 3), c(5, 15, 2), c(4, 8, 4), c(2, 6, 3), c(2, 5, 4), c(12, 12, 3))) {
        d <- inner(".tl_regular_design")(case[1], case[2], case[3], 1 / 3)
        info <- paste(case, collapse = "-")
        times <- tabulate(d$trait, case[1])
        expect_lte(diff(range(times)), 1, label = info)
        # At least one statement of each block is positive.
        # ES: Al menos una afirmación de cada bloque es positiva.
        positive <- tapply(d$direction > 0, rep(seq_len(case[2]), each = case[3]), sum)
        expect_true(all(positive >= 1), info = info)
        expect_equal(sum(d$direction < 0), round(case[2] * case[3] / 3), info = info)
        read <- inner(".tl_plan_text")(d$text, case[3], assumed)
        expect_length(read$unread, 0)
        expect_true(all(read$design$status == "ok"), info = info)
        expect_equal(nrow(read$plan$input$blocks), case[2], info = info)
    }
})

test_that("the extra blocks link the others without repeating a pair", {
    for (size in 2:4) {
        d <- inner(".tl_regular_design")(3, 9, size, 1 / 3, links = ceiling(8 / (size - 1)))
        p <- planOf(d$text, size)$input
        expect_length(unique(inner(".tl_block_groups")(p$blocks)), 1)
        expect_false(any(duplicated(p$pairs[c("first", "second")])))
    }
})

test_that("the assumed parameters are the ones asked for", {
    p <- planOf(inner(".tl_regular_design")(3, 6, 3)$text, 3)
    expect_equal(range(abs(p$std)), c(0.45, 0.85))
    expect_equal(sign(p$std), p$input$direction)
    expect_equal(p$correlation[1, 2], 0.2)
    expect_equal(p$pars$unique, rep(1, 18))
    # A large sample chooses with the probabilities that the parameters imply.
    # ES: Una muestra grande elige con las probabilidades que implican los parámetros.
    withr::local_seed(1)
    y <- inner(".tl_simulate")(20000, p$input, p$pars, p$correlation)$y
    l <- p$pars$loading
    a <- p$input$pairs$first
    b <- p$input$pairs$second
    spread <- sqrt(l[a]^2 + l[b]^2 + 2 - 2 * l[a] * l[b] *
                       p$correlation[cbind(p$input$trait[a], p$input$trait[b])])
    expect_equal(as.vector(colMeans(y)), stats::pnorm(-p$pars$threshold / spread),
                 tolerance = 0.02)
})

test_that("the fast estimation of the simulation equals the main one", {
    p <- planOf(inner(".tl_regular_design")(3, 6, 3)$text, 3)
    input <- p$input
    n <- 500
    input$y <- withr::with_seed(4, inner(".tl_simulate")(n, input, p$pars, p$correlation)$y)
    colnames(input$y) <- paste0("i", input$pairs$first, "i", input$pairs$second)
    input$used <- seq_len(n)
    input$n_total <- n
    input$partial <- FALSE
    input$format <- "ranks"
    quick <- inner(".tl_quick_fit")(input)
    slow <- inner(".tl_fit_model")(input)
    expect_equal(length(quick$problems), length(slow$problems))
    for (column in c("std", "std_se", "lower", "upper"))
        expect_equal(quick$loadings[[column]], slow$loadings[[column]], tolerance = 1e-4,
                     info = column)
    expect_equal(quick$correlations$r, slow$correlations$r, tolerance = 1e-4)
    expect_equal(quick$correlations$se, slow$correlations$se, tolerance = 1e-4)
})

test_that("the verdict and the advice follow their rules", {
    size <- function(n, usable = 100, error = 0.08, coverage = 0.95) list(
        n = n, samples = 100, usable = usable, error = error, error_low = error - 0.005,
        error_high = error + 0.005, loading = list(coverage = coverage))
    verdict <- inner(".tl_size_verdict")
    expect_equal(verdict(size(300)), "enough")
    expect_equal(verdict(size(300, usable = 80)), "usable")
    expect_equal(verdict(size(300, usable = 93)), "borderline")
    expect_equal(verdict(size(300, error = 0.12)), "error")
    expect_equal(verdict(size(300, error = 0.098)), "borderline")
    expect_equal(verdict(size(300, coverage = 0.85)), "coverage")
    expect_equal(verdict(list(n = 50, samples = 100, usable = 3)), "usable")

    advice <- inner(".tl_size_advice")
    three <- list(size(200, error = 0.13), size(400), size(800))
    expect_equal(advice(three, c("error", "enough", "enough"), 0.1),
                 list(n = 400, below = 200, guess = NA))
    # A size does not count if a larger one fails.
    # ES: Un tamaño no cuenta si uno mayor falla.
    expect_equal(advice(three, c("enough", "error", "enough"), 0.1)$n, 800)
    two <- list(size(200, error = 0.2), size(400, error = 0.14))
    guess <- advice(two, c("error", "error"), 0.1)
    expect_true(is.na(guess$n))
    expect_equal(guess$guess, 850)
    # Without any progress between sizes, no number is promised.
    # ES: Sin avance entre tamaños no se promete ningún número.
    flat <- list(size(200, error = 0.14), size(400, error = 0.14))
    expect_true(is.na(advice(flat, c("error", "error"), 0.1)$guess))
})

test_that("the blocks needed reach the target", {
    needed <- inner(".tl_blocks_needed")(3, 10, 3, 1 / 3, 0.72, 0.80, assumed)
    expect_gt(needed$blocks, 10)
    expect_gte(round(needed$reliability, 2), 0.80)
    expect_null(inner(".tl_blocks_needed")(3, 4, 2, 0, 0.2, 0.95, assumed))
})

test_that("the plan shows its tables, texts, plots and code", {
    res <- quickPlan(nBlocks = 6, simulate = TRUE, sizes = "300, 600", samples = 20,
                     compare = TRUE, showReport = TRUE)
    expect_null(noticesOf(res))
    expect_equal(nrow(res$design$asDF), 3)
    sizes <- res$sizesTable$asDF
    expect_equal(as.numeric(sizes$n), c(300, 600))
    # More persons, less error.
    # ES: Más personas, menos error.
    expect_lt(sizes$errorL[2], sizes$errorL[1])
    expect_match(res$keySummary$content, "never from real ones")
    # The table and the key findings give the same margin.
    # ES: La tabla y los hallazgos clave dan el mismo margen.
    note <- paste(vapply(res$sizesTable$notes, function(note) note$note, ""), collapse = " ")
    margin <- sub(".*off by up to ([0-9]+) points.*", "\\1", note)
    expect_match(res$keySummary$content,
                 paste0("With 20 samples, .* up to ", margin, " points"))
    expect_match(res$decision$content, "Any claim about validity")
    expect_match(res$methods$content, "20 samples were simulated")
    expect_match(res$reportCode$content, "SYNTHETIC DATA")
    expect_silent(parse(text = res$reportCode$content))
    names <- vapply(res$items, function(item) item$name, character(1))
    images <- Filter(function(item) inherits(item, "Image"), res$items)
    expect_length(images, 3)
    for (image in images) {
        expect_true(image$visible, info = image$name)
        guide <- res[[paste0(image$name, "Guide")]]
        for (point in c("Objective", "X axis", "Y axis", "Expected pattern", "Warning sign",
                        "Possible decision"))
            expect_match(guide$content, point, fixed = TRUE, info = image$name)
        expect_equal(match(paste0(image$name, "Guide"), names), match(image$name, names) + 1)
    }
    # No paragraph or point goes without a title in bold.
    # ES: Ningún párrafo ni punto va sin un título en negrita.
    for (item in Filter(function(item) inherits(item, "Html") && item$visible, res$items)) {
        texts <- regmatches(item$content, gregexpr("<(p|li) [^>]*>[^\n]*", item$content))[[1]]
        expect_equal(texts[!grepl("^<[^>]*>[[:space:]]*<b>|font-weight: bold", texts)],
                     character(0), info = item$name)
    }
    draw <- c(sizePlot = ".tl_plot_sizes", recoveryPlot = ".tl_plot_recovery",
              designPlot = ".tl_plot_designs")
    withr::local_pdf(NULL)
    for (name in names(draw))
        expect_no_error(print(inner(draw[[name]])(
            res[[name]]$state, ggplot2::theme_minimal(), grDevices::hcl.colors(4))))

    # The same seed gives the same plan, and the session keeps its random state.
    # ES: La misma semilla da el mismo plan, y la sesión conserva su estado aleatorio.
    withr::local_seed(9)
    before <- .Random.seed
    again <- quickPlan(nBlocks = 6, simulate = TRUE, sizes = "600", samples = 20, showGuides = FALSE)
    expect_identical(.Random.seed, before)
    expect_equal(again$sizesTable$asDF$errorL, sizes$errorL[2])
    # One size has no plot of sizes, and the interpretations stay without the help.
    # ES: Con un tamaño no hay gráfico de tamaños, y las interpretaciones siguen sin las
    # ayudas.
    expect_false(again$sizePlot$visible)
    guides <- Filter(function(item) grepl("Guide$", item$name), again$items)
    expect_false(any(vapply(guides, function(item) item$visible, logical(1))))
    for (item in c("reachInterp", "sizesInterp", "recoveryInterp", "decision"))
        expect_true(again[[item]]$visible, info = item)
})

test_that("a design written as text is planned as it is", {
    sim <- threeByThree(4, 10, links = 2)
    res <- quickPlan(declare = "text", designText = sim$text, blockSize = "three", compare = TRUE)
    expect_null(noticesOf(res))
    expect_equal(sum(res$design$asDF$reversed), 4)
    expect_match(as.character(res$designs$asDF$name[1]), "Your design (6 blocks of 3)", fixed = TRUE)
    # Without a regular design there is no number of blocks to advise.
    # ES: Sin un diseño regular no hay un número de bloques que aconsejar.
    expect_match(res$keySummary$content, "has not been simulated yet")
})

test_that("what cannot be simulated is explained", {
    expect_problem <- function(pattern, ...) {
        res <- quickPlan(...)
        expect_match(noticesOf(res), pattern, info = pattern)
        expect_false(res$design$visible)
        expect_false(res$decision$visible)
    }
    expect_problem("No design is declared yet", declare = "text")
    expect_problem("must be smaller", loadingLow = 0.9)
    expect_problem("lowest possible", traitR = -0.6)
    expect_problem("123 comparisons", nBlocks = 41)
    expect_null(noticesOf(quickPlan(nBlocks = 40)))
    expect_problem("two traits", blockSize = "two", nTraits = 2)
    expect_problem("at least two statements", nTraits = 12, nBlocks = 3)
    expect_problem("more than one block", links = 30)
    expect_problem("not", declare = "text", blockSize = "two", designText = "A: a, b\nB: c\na, b, c")

    res <- quickPlan(simulate = TRUE, sizes = "10, abc")
    expect_false(res$sizesTable$visible)
    expect_match(res$keySummary$content, "cannot be used: 10 and abc")
})

test_that("very few persons give no numbers instead of false ones", {
    res <- quickPlan(nBlocks = 12, reversePct = 0, simulate = TRUE, sizes = "50", samples = 40)
    sizes <- res$sizesTable$asDF
    expect_match(as.character(sizes$verdict), "Few usable")
    # It does not go on once less than half of the solutions can be usable.
    # ES: No sigue cuando ya no puede ser utilizable ni la mitad de las soluciones.
    expect_match(paste(vapply(res$sizesTable$notes, function(note) note$note, ""),
                       collapse = " "), "stopped early.*after 1[0-9] samples with 50 persons")
    expect_match(res$keySummary$content, "None of the sample sizes")
})

test_that("the syntax for Mplus has the comparisons and signs of the model", {
    for (size in 2:4) {
        d <- inner(".tl_regular_design")(3, 6, size, 1 / 3, links = 2)
        input <- planOf(d$text, size)$input
        text <- inner(".tl_mplus_syntax")(input$blocks, input$trait, input$direction)
        said <- unique(regmatches(text, gregexpr("i[0-9]+i[0-9]+", text))[[1]])
        expect_equal(said, paste0("i", input$pairs$first, "i", input$pairs$second), info = size)
        # Every starting value of a loading has the sign of its direction.
        # ES: Cada valor inicial de una carga tiene el signo de su dirección.
        first <- regmatches(text, gregexpr("[*]-?[0-9]+ [(]L[0-9]+[)]", text))[[1]]
        number <- as.integer(gsub(".*L|[)]", "", first))
        expect_equal(as.numeric(gsub("[*]| .*", "", first)), input$direction[number], info = size)
        expect_match(text, "ULSMV")
    }
    res <- runText(threeByThree(5, 400), "ranks", estimate = TRUE, showMplus = TRUE)
    expect_true(res$mplus$visible)
    expect_match(res$mplusCode$content, "i1i2")
    expect_match(res$mplusCode$content, "^! R: write.table.*answers.dat")
    for (title in c("File", "Starting values", "Numbers", "Answers"))
        expect_match(res$mplus$content, paste0("<b>", title, ":</b>"), fixed = TRUE)
    expect_false(runText(threeByThree(5, 400), "ranks", showMplus = TRUE)$mplus$visible)
})
