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
# The figures that the README, the manual and data/README.md give for the examples.
# ES: Las cifras que dan el README, el manual y data/README.md para los ejemplos.
#
#   1. The two simulated examples, run as a person would declare them.
#   2. The four real datasets (HEXACO-60; Li et al., 2025): three give scores and in the
#      second one two traits cannot be told apart.
#   3. The default plan of the simulation, and what the manual says to expect from it.
# It stops if a figure is no longer the documented one: then the document is what has to
# change, unless the change was not intended.
# ES: 1: los dos ejemplos simulados, tal como los declararía una persona. 2: las cuatro
#   bases reales (HEXACO-60; Li et al., 2025): tres dan puntuaciones y en la segunda no se
#   distinguen dos rasgos. 3: el plan por defecto de la simulación y lo que el manual dice
#   que cabe esperar de él. Se detiene si una cifra ya no es la documentada: entonces lo
#   que hay que cambiar es el documento, salvo que el cambio no fuera intencionado.
#
# Run / Ejecutar: Rscript validation/documented_examples.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(ThurstoneLab))
options(width = 160)
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
cores <- if (.Platform$OS.type == "unix") max(1, parallel::detectCores()) else 1

# The report has characters that some systems cannot print; that says nothing here.
# ES: El informe tiene caracteres que algunos sistemas no pueden imprimir; aquí no importa.
quiet <- function(expr) withCallingHandlers(expr, warning = function(w)
    if (grepl("cannot be translated", conditionMessage(w))) invokeRestart("muffleWarning"))

# Declares a dataset by the names of its columns, as the guides say: blocks of three in
# order, the trait in `letter` and `_r` in the reverse-keyed statements.
# ES: Declara una base por los nombres de sus columnas, como dicen las guías: bloques de
# tres en orden, el rasgo en `letter` y `_r` en las afirmaciones inversas.
analyse <- function(file, letters, letter, ...) {
    data <- utils::read.csv(file.path("data", file))
    names <- setdiff(names(data), c("id", "group"))
    trait <- sub(letter, "\\1", names)
    reversed <- grepl("_r$", names)
    stopifnot(trait %in% letters)
    quiet(tfc(data = data, estimate = TRUE, ...,
              traits = lapply(letters, function(k) list(
                  label = k, vars = as.list(names[trait == k & !reversed]),
                  reversed = as.list(names[trait == k & reversed]))),
              blocks = lapply(seq_len(length(names) / 3), function(b)
                  stats::setNames(as.list(names[3 * b - 2:0]), c("s1", "s2", "s3")))))
}
simulated <- "^s[0-9]+_([ABC])(_r)?$"
real <- "^b[0-9]+_([HEXACO])[0-9]+(_r)?$"
hexaco <- c("H", "E", "X", "A", "C", "O")
plan <- function(reverse, size) {
    d <- helper(".tl_regular_design")(3, 10, 3, reverse)
    made <- helper(".tl_plan_text")(d$text, 3, list(loadings = c(0.45, 0.85), r = 0,
                                                    attraction = 1, seed = 2026))$plan
    list(size = size, reverse = reverse,
         reliability = mean(helper(".tl_plan_design")(made)),
         found = helper(".tl_plan_size")(made, size, 100))
}
jobs <- c(
    list(function() analyse("thurstonelab_blocks3.csv", c("A", "B", "C"), simulated,
                            modelLmean = TRUE, modelSimple5 = TRUE, showContrast = TRUE),
         function() analyse("thurstonelab_groups.csv", c("A", "B", "C"), simulated, group = "group")),
    lapply(1:4, function(v) function()
        analyse(sprintf("thurstonelab_hexaco_v%d.csv", v), hexaco, real)),
    lapply(c(150, 200, 300, 400, 1000), function(n) function() plan(1 / 3, n)),
    lapply(c(300, 1000), function(n) function() plan(0, n)))
found <- parallel::mclapply(jobs, function(job) job(), mc.cores = cores, mc.preschedule = FALSE)
stopifnot(!vapply(found, inherits, logical(1), "try-error"))

# `documented` as it is written, with its decimals.
# ES: `documented` tal como está escrito, con sus decimales.
check <- function(what, value, documented, digits = 2) {
    cat(sprintf("%-52s %s\n", what, paste(formatC(value, digits = digits, format = "f"), collapse = " / ")))
    if (!isTRUE(all.equal(round(unname(value), digits), documented, tolerance = 1e-8)))
        stop(what, ": the documents say ", paste(documented, collapse = " / "))
}

# --- 1. Simulated examples ------------------------------------------------------
cat("1. Simulated blocks of three (README, manual)\n")
one <- found[[1]]
fit <- one$fit$asDF
check("Chi-square, degrees of freedom", c(fit$chisq, fit$df), c(382, 372), 0)
check("p, CFI, RMSEA, its interval, SRMR",
      unlist(fit[c("p", "cfi", "rmsea", "lower", "upper", "srmr")]),
      c(.352, .998, .005, 0, .013, .046), 3)
check("Correlations between traits", one$correlations$asDF$r, c(.02, .02, -.04))
check("Smallest and largest loading", range(abs(one$loadings$asDF$std)), c(.42, .89))
check("Reliabilities", one$scores$asDF$reliability, c(.64, .66, .64))
models <- one$modelsTable$asDF
check("CFI of latent means and of the model without traits", models$cfi[-1], c(.998, .307), 3)
check("Smallest and largest classical correlation", range(one$contrastPlot$state$classical), c(.28, .40))

cat("\n   Simulated blocks in two groups (manual)\n")
two <- found[[2]]
flagged <- which(!is.na(two$dif$asDF$review))
check("Blocks for review", flagged, 5, 0)
check("Difference in trait A, without them and with every block",
      unlist(two$impact$asDF[1, c("difference", "all")]), c(.58, .72))

# --- 2. Real datasets -----------------------------------------------------------
cat("\n2. HEXACO-60, versions 1 to 4 (data/README.md)\n")
documented <- list(
    list(n = 542, fit = c(.825, .028), reliability = c(.59, .68), held = 0),
    list(n = 539, fit = c(.824, .028)),
    list(n = 549, fit = c(.798, .028), reliability = c(.50, .67), held = 0),
    list(n = 536, fit = c(.885, .024), reliability = c(.56, .72), held = 2))
for (v in 1:4) {
    r <- found[[2 + v]]
    d <- documented[[v]]
    fit <- r$fit$asDF
    check(sprintf("Version %d: persons", v), fit$n, d$n, 0)
    check("   CFI, RMSEA", c(fit$cfi, fit$rmsea), d$fit, 3)
    if (is.null(d$reliability)) {
        # No scores. ES: Sin puntuaciones.
        stopifnot(!r$scores$visible)
        o <- r$correlations$asDF
        at <- which.max(abs(o$r))
        stopifnot(setequal(as.character(unlist(o[at, c("first", "second")])), c("H", "X")))
        check("   No scores; correlation between H and X", o$r[at], -.83)
    } else {
        stopifnot(r$scores$visible)
        check("   Lowest and highest reliability", range(r$scores$asDF$reliability), d$reliability)
        check("   Unique variances kept at .05", length(r$fit$state$held), d$held, 0)
    }
}

# --- 3. Default plan ------------------------------------------------------------
cat("\n3. Ten blocks of three, loadings from .45 to .85, 100 samples of each size (manual)\n")
verdict <- character(0)
plans <- found[-(1:6)]
for (p in plans) {
    f <- p$found
    word <- helper(".tl_size_verdict")(f)
    verdict <- c(verdict, word)
    cat(sprintf(paste("%3.0f%% reverse-keyed, %4d persons: usable %d of %d; bias of the loadings %.1f%%, of the",
                      "correlations %.3f; reliability real %.2f and reported %.2f; %s\n"),
                100 * p$reverse, p$size, f$usable, f$samples, 100 * f$loading$bias, f$r$bias,
                mean(f$trait$reliability), mean(f$trait$reported), paste(word, collapse = " ")))
}
check("Reliability of the design, mixed and all positive", c(plans[[1]]$reliability, plans[[6]]$reliability),
      c(.74, .62))
bias <- function(k, part) plans[[k]]$found[[part]]$bias
gap <- function(k) with(plans[[k]]$found$trait, mean(reported - reliability))
stopifnot(
    # 200 persons are not enough and 400 are. ES: 200 personas no bastan y 400 sí.
    verdict[2] != verdict[4], verdict[4] == verdict[5],
    # Mixed directions and 300 or more: no bias in the loadings; 150: many samples fail.
    # ES: Direcciones mezcladas y 300 o más: cargas sin sesgo; 150: muchas muestras fallan.
    abs(bias(3, "loading")) < 0.03, abs(bias(4, "loading")) < 0.03, abs(bias(5, "loading")) < 0.03,
    plans[[1]]$found$usable < 85,
    # All positive: biased correlations even with 1000. ES: Todo positivo: correlaciones
    # sesgadas aun con 1000.
    abs(bias(7, "r")) > 0.03, abs(bias(5, "r")) < 0.02,
    # With few persons the reported reliability is too high.
    # ES: Con pocas personas la fiabilidad informada es demasiado alta.
    gap(1) > 0.01, gap(1) > gap(5))
cat("\nEverything agrees\n")
