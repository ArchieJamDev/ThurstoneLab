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
# Comparison between groups and precision along the trait.
# ES: Comparación entre grupos y precisión a lo largo del rasgo.
#
# Part 1 estimates both groups of the example at once in lavaan, without the block
# that was made different, with every loading, unique variance and threshold
# equal, and compares the means and
# standard deviations of the traits with those of the module, which only
# estimates each group on its own. Part 2 compares the error at each score with the
# real error of simulated persons. False alarms, detection and coverage are in
# group_designs.R.
# ES: La parte 1 estima a la vez los dos grupos del ejemplo en lavaan, sin el
# bloque que se hizo distinto y con todas las cargas, varianzas únicas y umbrales iguales, y compara las medias y desviaciones
# de los rasgos con las del módulo, que solo estima cada grupo por separado. La
# parte 2 compara el error en cada puntuación con el error real de personas
# simuladas. Las falsas alarmas, la detección y la cobertura están en
# group_designs.R.
#
# Run / Ejecutar: Rscript validation/group_comparison.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(lavaan)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")

as_input <- function(y, direction) {
    n <- length(direction)
    blocks <- matrix(seq_len(n), ncol = 3, byrow = TRUE)
    pairs <- helper(".tl_pair_numbers")(blocks)
    colnames(y) <- paste0("i", pairs$first, "i", pairs$second)
    list(statements = paste0("q", seq_len(n)), block_no = seq_len(n / 3), traits = c("A", "B", "C"), trait = rep(1:3, n / 3),
         direction = direction, blocks = blocks, pairs = pairs, y = y,
         used = seq_len(nrow(y)), n_total = nrow(y), partial = FALSE, format = "ranks")
}
compare <- function(first, second) {
    fits <- lapply(list(first, second), helper(".tl_fit_model"))
    if (any(vapply(fits, function(f) length(f$problems) > 0 || is.null(f$loadings), logical(1))))
        return(NULL)
    values <- lapply(fits, helper(".tl_group_values"), first)
    helper(".tl_compare_groups")(values[[1]], values[[2]], first)
}

# --- 1. Against both groups at once in lavaan ---------------------------------
data <- utils::read.csv("data/thurstonelab_groups.csv")
ranks <- as.matrix(data[-(1:2)])[, -(13:15)]
blocks <- matrix(1:27, ncol = 3, byrow = TRUE)
direction <- ifelse(grepl("_r$", colnames(ranks)), -1, 1)
pairs <- helper(".tl_pair_numbers")(blocks)
y <- (ranks[, pairs$first] < ranks[, pairs$second]) * 1
of <- split(seq_len(nrow(y)), data$group)
inputs <- lapply(of, function(rows) as_input(y[rows, ], direction))
module <- compare(inputs[[1]], inputs[[2]])

syntax <- helper(".tl_model_syntax")(blocks, inputs[[1]]$trait, direction)
syntax <- sub("\n# Standardized loadings.*", "", syntax)
for (k in 1:3)
    syntax <- sub(sprintf("Trait%d ~~ 1 * Trait%d", k, k),
                  sprintf("Trait%d ~~ c(1, NA) * Trait%d\nTrait%d ~ c(0, NA) * 1", k, k, k),
                  syntax, fixed = TRUE)
colnames(y) <- colnames(inputs[[1]]$y)
# The intercepts stay at 0 in both groups. With equal thresholds alone lavaan
# frees them in the second group, and then the means of the traits have no single
# solution: each run can stop at different ones with the same fit.
both <- suppressWarnings(lavaan(
    syntax, data.frame(y, group = data$group), group = "group", ordered = colnames(y),
    group.equal = c("thresholds", "intercepts"), auto.fix.first = FALSE, auto.th = TRUE,
    parameterization = "theta", estimator = "ULSMV"))
stopifnot(lavInspect(both, "converged"))
e <- parameterEstimates(both)
pick <- function(op, mean) vapply(1:3, function(k) e$est[
    e$group == 2 & e$op == op & e$lhs == paste0("Trait", k) &
        e$rhs == (if (mean) "" else paste0("Trait", k))], numeric(1))
found <- data.frame(trait = c("A", "B", "C"), lavaan_mean = pick("~1", TRUE),
                    module_mean = module$impact_all$difference,
                    lavaan_sd = sqrt(pick("~~", FALSE)), module_sd = module$impact_all$sd)
cat("1. Nine blocks as equal, lavaan (both groups at once) and module\n")
print(found, digits = 3, row.names = FALSE)
stopifnot(length(module$flagged) == 0,
          abs(found$lavaan_mean - found$module_mean) < 0.05,
          abs(found$lavaan_sd - found$module_sd) < 0.05)

# --- 2. Error at each score ---------------------------------------------------
set.seed(1)
loading <- stats::runif(30, 0.55, 0.85) * as.vector(vapply(1:10, function(b)
    ifelse(1:3 == (b - 1) %% 3 + 1, -1, 1), numeric(3)))
average <- stats::runif(30, -0.5, 0.5)
trait <- rep(1:3, 10)
correlation <- matrix(0.3, 3, 3)
diag(correlation) <- 1
answers <- function(theta, average) {
    n <- nrow(theta)
    u <- sweep(theta[, trait], 2, loading, `*`) + rep(average, each = n) +
        matrix(stats::rnorm(30 * n), n) * rep(sqrt(1 - loading^2), each = n)
    pairs <- helper(".tl_pair_numbers")(matrix(1:30, ncol = 3, byrow = TRUE))
    (u[, pairs$first] > u[, pairs$second]) * 1
}
persons <- function(n) matrix(stats::rnorm(3 * n), n) %*% chol(correlation)
set.seed(2)
theta <- persons(6000)
input <- as_input(answers(theta, average), sign(loading))
pars <- list(loading = loading, unique = 1 - loading^2, trait = trait,
             threshold = average[input$pairs$second] - average[input$pairs$first])
curve <- helper(".tl_precision_curve")(input, pars, correlation)
scores <- helper(".tl_scores")(input$y, input$blocks, pars, correlation)
result <- do.call(rbind, lapply(c(-1.5, -1, -0.5, 0, 0.5, 1, 1.5), function(level) {
    near <- abs(scores$score - level) < 0.2
    data.frame(score = level, persons = sum(near),
               curve = sqrt(mean(curve$se[curve$level == level]^2)),
               module_se = sqrt(mean(scores$se[near]^2)),
               real_error = sqrt(mean((scores$score - theta)[near]^2)))
}))
cat("\n2. Error at each score, over the three traits\n")
print(result, digits = 3, row.names = FALSE)
stopifnot(abs(result$curve - result$module_se) < 0.03,
          abs(result$curve - result$real_error) < 0.06)
