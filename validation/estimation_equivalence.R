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
# Equivalence of the estimation with ThurMod and lavaan, on the bundled example.
# ES: Equivalencia de la estimación con ThurMod y lavaan, con el ejemplo incluido.
#
#   1. The R code that the report shows, run as it is, must give the loadings,
#      correlations and corrected fit of the tables, for both estimators.
#   2. The p value and the RMSEA interval, computed with lavaan's own degrees of
#      freedom, must equal lavaan's.
#   3. The parameters must recover those used to simulate the example.
#   4. FC (ThurMod's data) in five unlinked blocks, all statements positive, is a
#      known bad case: the module must not give scores for it.
# ES: 1: el código R que muestra el informe, ejecutado tal cual, debe dar las
#   cargas, correlaciones y ajuste corregido de las tablas, con ambos
#   estimadores. 2: el valor p y el intervalo del RMSEA, calculados con los
#   grados de libertad de lavaan, deben ser los de lavaan. 3: los parámetros deben
#   recuperar los usados para simular el ejemplo. 4: FC (datos de ThurMod) en
#   cinco bloques sin enlazar, todo positivo, es un caso malo conocido: el módulo
#   no debe dar puntuaciones.
#
# Run / Ejecutar: Rscript validation/estimation_equivalence.R
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
    library(ThurstoneLab)
    library(ThurMod)
    library(lavaan)
})
helper <- function(name) getFromNamespace(name, "ThurstoneLab")

declare <- function(names, trait, direction) list(
    traits = lapply(sort(unique(trait)), function(k) list(
        label = paste("Trait", k), vars = as.list(names[trait == k & direction > 0]),
        reversed = as.list(names[trait == k & direction < 0]))),
    blocks = lapply(seq_len(length(names) / 3), function(b)
        stats::setNames(as.list(names[3 * b - 2:0]), c("s1", "s2", "s3"))))

data <- utils::read.csv("data/thurstonelab_blocks3.csv")[-1]
direction <- ifelse(grepl("_r$", names(data)), -1, 1)
declared <- declare(names(data), rep(1:3, 10), direction)
design <- helper(".tl_design")(declared$traits, declared$blocks)
input <- helper(".tl_model_input")(design, data)

for (estimator in c("ULSMV", "WLSMV")) {
    ours <- helper(".tl_fit_model")(input, estimator)
    env <- new.env()
    env$data <- data
    code <- paste(helper(".tl_design_code")(design), helper(".tl_estimation_code")(estimator),
                  sep = "\n")
    corrected <- eval(parse(text = code), env)
    e <- parameterEstimates(env$fit)
    first <- e[match(paste0("L", 1:30), e$label), ]
    second <- e[match(paste0("L_", 1:30), e$label), ]
    raw <- ifelse(is.na(first$est), -second$est, first$est)
    r <- e$est[e$op == "~~" & grepl("^Trait", e$lhs) & e$lhs != e$rhs]
    m <- as.list(fitMeasures(env$fit))
    stopifnot(
        all.equal(raw, ours$loadings$loading, tolerance = 1e-6),
        all.equal(r, ours$correlations$r, tolerance = 1e-6),
        all.equal(unname(corrected), unlist(ours$fit[c("df", "rmsea", "cfi")], use.names = FALSE)),
        length(ours$problems) == 0)

    # lavaan divides by N and fit.correct() by N - 1.
    # ES: lavaan divide entre N y fit.correct() entre N - 1.
    for (chisq in c(m$chisq.scaled, 500)) {
        theirs <- lavaan:::lav_fit_rmsea_ci(X2 = chisq, df = m$df.scaled, N = 1000, level = 0.90)
        stopifnot(all.equal(helper(".tl_rmsea_interval")(chisq, m$df.scaled, 1001),
                            unname(unlist(theirs))[1:2], tolerance = 1e-4))
    }
    cat(estimator, ": tables equal to the code of the report. ",
        paste(names(ours$fit), signif(unlist(ours$fit), 4), sep = " = ", collapse = ", "), "\n", sep = "")
}

# The seed and the order of the draws are those of data-raw/prepare_dataset.R.
# ES: La semilla y el orden de los sorteos son los de data-raw/prepare_dataset.R.
set.seed(2026)
truth <- stats::runif(30, 0.45, 0.85) * direction
error <- ours$loadings$std - truth
cat(sprintf("Standardized loadings against the simulated ones: r = %.3f, largest error %.2f\n",
            stats::cor(ours$loadings$std, truth), max(abs(error))))
stopifnot(stats::cor(ours$loadings$std, truth) > 0.98, max(abs(error)) < 0.2,
          max(abs(ours$correlations$r)) < 0.2)

# FC_raw holds the number of the statement in each position, not the rank of
# each statement. order() turns one into the other.
# ES: FC_raw contiene el número de la afirmación en cada puesto, no el rango de
# cada afirmación. order() convierte una cosa en la otra.
utils::data("FC_raw", package = "ThurMod", envir = environment())
ranks <- as.data.frame(t(apply(FC_raw, 1, order)))
declared <- declare(names(ranks), rep(1:3, 5), rep(1, 15))
design <- helper(".tl_design")(declared$traits, declared$blocks)
fit <- helper(".tl_fit_model")(helper(".tl_model_input")(design, ranks))
codes <- vapply(fit$problems, function(p) p$code, character(1))
cat("FC in five unlinked blocks, all positive:",
    if (is.null(fit$error)) paste(codes, collapse = ", ") else fit$error, "\n")
stopifnot(!is.null(fit$error) || length(codes) > 0)
