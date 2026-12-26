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
# Scores against ThurMod::get.scores() and against known traits.
# ES: Puntuaciones frente a ThurMod::get.scores() y frente a rasgos conocidos.
#
# get.scores() of ThurMod 1.1.20 departs from the model that lavaan estimates:
#   a. It adds the thresholds to the mean difference of utility. In lavaan a
#      statement is preferred above the threshold, so they are subtracted.
#   b. It fills the unique variances of the statements with those of the
#      comparisons (e1e2, e1e3...), which are sums of two.
#   c. It stops after two iterations of the optimizer.
# Part 1 shows (a) without any scoring code: the model reproduces the observed
# proportions only with the thresholds subtracted. Part 2 corrects a copy of
# get.scores() in the three points and compares it with the module. Part 3
# compares both versions with the traits that generated the example.
# ES: get.scores() de ThurMod 1.1.20 se aparta del modelo que estima lavaan: (a)
# suma los umbrales a la diferencia media de utilidad, cuando en lavaan se
# prefiere una afirmación por encima del umbral, así que se restan; (b) llena las
# varianzas únicas de las afirmaciones con las de las comparaciones, que son
# sumas de dos; (c) se detiene tras dos iteraciones del optimizador. La parte 1
# muestra (a) sin ningún código de puntuación; la parte 2 corrige una copia de
# get.scores() en los tres puntos y la compara con el módulo; la parte 3 compara
# ambas versiones con los rasgos que generaron el ejemplo.
#
# Run / Ejecutar: Rscript validation/scores_equivalence.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(ThurMod)
    library(lavaan)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")

ranks <- as.matrix(utils::read.csv("data/thurstonelab_blocks3.csv")[-1])
direction <- ifelse(grepl("_r$", colnames(ranks)), -1, 1)
itf <- rep(1:3, 10)
blocks <- matrix(1:30, ncol = 3, byrow = TRUE)
traits <- lapply(1:3, function(k) list(
    label = c("A", "B", "C")[k], vars = as.list(colnames(ranks)[itf == k & direction > 0]),
    reversed = as.list(colnames(ranks)[itf == k & direction < 0])))
design <- helper(".tl_design")(traits, lapply(1:10, function(b) colnames(ranks)[blocks[b, ]]))
input <- helper(".tl_model_input")(
    design, helper(".tl_answers")(design, as.data.frame(ranks), NULL, "ranks", FALSE))
y <- as.data.frame(input$y)
fit <- lavaan(helper(".tl_model_syntax")(blocks, itf, direction), data = y, ordered = TRUE,
              auto.fix.first = FALSE, auto.th = TRUE, parameterization = "theta",
              estimator = "ULSMV")
model <- helper(".tl_fit_model")(input)
pars <- model$pars

# --- 1. Sign of the thresholds ------------------------------------------------
first <- c(1, 1, 2) + rep(3 * (0:9), each = 3)
second <- c(2, 3, 3) + rep(3 * (0:9), each = 3)
total <- vapply(1:30, function(k) {
    slope <- c(0, 0, 0)
    slope[itf[first[k]]] <- pars$loading[first[k]]
    slope[itf[second[k]]] <- -pars$loading[second[k]]
    drop(slope %*% model$correlation %*% slope) + pars$unique[first[k]] + pars$unique[second[k]]
}, numeric(1))
error <- function(sign) max(abs(stats::pnorm(sign * pars$threshold / sqrt(total)) - colMeans(y)))
cat(sprintf("Largest error in the proportions: thresholds subtracted %.3f, added %.3f\n",
            error(-1), error(1)))
stopifnot(error(-1) < 0.02, error(1) > 0.5)

# --- 2. Corrected copy of get.scores() ----------------------------------------
change <- function(source, from, to) {
    stopifnot(sum(grepl(from, source, fixed = TRUE)) >= 1)
    sub(from, to, source, fixed = TRUE)
}
source <- deparse(get.scores)
source <- change(source, "maxit = 2)", "maxit = 500)")
source <- change(source, "thres <- thres[i.name(blocks)]", "thres <- -thres[i.name(blocks)]")
source <- append(source, "unis[] <- unique_of_statements",
                 grep("names(unis) <- i.name(blocks)", source, fixed = TRUE))
env <- new.env(parent = asNamespace("ThurMod"))
env$unique_of_statements <- pars$unique
corrected <- eval(parse(text = source), env)
persons <- 1:25
theirs <- corrected(as.matrix(y)[persons, ], blocks, itf, fit, mp = rep(0, 3), sp = model$correlation)
ours <- helper(".tl_scores")(input$y[persons, ], blocks, pars, model$correlation)
cat(sprintf("Corrected get.scores(): largest difference %.1e in the score, %.1e in the error\n",
            max(abs(theirs$fs - ours$score)), max(abs(theirs$se - ours$se))))
stopifnot(max(abs(theirs$fs - ours$score)) < 1e-3, max(abs(theirs$se - ours$se)) < 1e-3)

# --- 3. Known traits ------------------------------------------------------------
# The seed and the order of the draws are those of data-raw/prepare_dataset.R.
# ES: La semilla y el orden de los sorteos son los de data-raw/prepare_dataset.R.
set.seed(2026)
invisible(stats::runif(60))
truth <- matrix(stats::rnorm(3000), ncol = 3)
published <- get.scores(as.matrix(y)[1:100, ], blocks, itf, fit, mp = rep(0, 3), sp = model$correlation)
all <- helper(".tl_scores")(input$y, blocks, pars, model$correlation)
describe <- function(name, score, se) {
    d <- score - truth[seq_len(nrow(score)), ]
    inside <- mean(abs(d) < 1.96 * se)
    cat(sprintf("%-28s mean error %s, 95%% intervals that hold the true value: %.1f%%\n", name,
                paste(sprintf("%.2f", colMeans(d)), collapse = " / "), 100 * inside))
    inside
}
invisible(describe("ThurMod 1.1.20, 100 persons", published$fs, published$se))
invisible(describe("Module, the same 100", all$score[1:100, ], all$se[1:100, ]))
inside <- describe("Module, all 1000", all$score, all$se)
r2 <- diag(stats::cor(all$score, truth))^2
cat("Reliability:", sprintf("%.2f", helper(".tl_reliability")(all)),
    " squared correlation with the true trait:", sprintf("%.2f", r2), "\n")
stopifnot(inside > 0.93, inside < 0.97, max(abs(helper(".tl_reliability")(all) - r2)) < 0.05)
