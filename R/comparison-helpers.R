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
# What the Thurstonian IRT model is compared with: ThurMod's other models, the
# classical count of the choices, and the choices themselves.
# ES: Aquello con lo que se compara el modelo IRT thurstoniano: los otros modelos
# de ThurMod, el conteo clásico de las elecciones y las propias elecciones.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_other_problem()
#
# Why one of ThurMod's other models cannot be estimated with this design, as a
# code, or NULL. Thurstone's case II lets every pair of statements correlate, so
# it needs all the statements on one scale and grows with their square; case III
# needs blocks of three or more to tell the unique variances apart.
# ES: Por qué uno de los otros modelos de ThurMod no se puede estimar con este
# diseño, como código, o NULL. El caso II de Thurstone deja correlacionar a cada
# par de afirmaciones, así que necesita todas las afirmaciones en una escala y
# crece con su cuadrado; el caso III necesita bloques de tres o más para separar
# las varianzas únicas.
# -----------------------------------------------------------------------------
.tl_other_problem <- function(input, model) {
    if (input$partial)
        return("partial")
    unlinked <- max(.tl_block_groups(input$blocks)) > 1
    if (model == "simple2" && unlinked)
        return("unlinked")
    if (model == "simple2" && length(input$statements) > 15)
        return("large")
    if (model == "simple3" && ncol(input$blocks) == 2)
        return("pairs")
    NULL
}

# -----------------------------------------------------------------------------
# .tl_fit_other()
#
# Estimates one of ThurMod's other models: "simple2", "simple3", "simple5",
# "lmean" or "uc". `irt` is the result of .tl_fit_model(), used to start the two
# models that share its parameters.
# ES: Estima uno de los otros modelos de ThurMod. `irt` es el resultado de
# .tl_fit_model(), que sirve de inicio a los dos modelos que comparten sus
# parámetros.
#
# Output: list(problem), or list(fit = one row, n_free, utilities (only lmean)).
# -----------------------------------------------------------------------------
.tl_fit_other <- function(input, model, estimator = "ULSMV", level = 0.95, irt = NULL) {

    problem <- .tl_other_problem(input, model)
    if (!is.null(problem))
        return(list(problem = problem))
    y <- as.data.frame(input$y[input$used, , drop = FALSE])
    syntax <- ThurMod::syntax.lavaan(input$blocks, input$trait, model)
    fixed <- integer(0)
    if (model == "simple3") {
        # ThurMod fixes one variance in the whole design, but each group of
        # linked blocks has its own scale and needs one.
        # ES: ThurMod fija una varianza en todo el diseño, pero cada grupo de
        # bloques enlazados tiene su propia escala y necesita una.
        groups <- .tl_block_groups(input$blocks)
        last <- groups[which(rowSums(input$blocks == length(input$statements)) > 0)[1]]
        fixed <- .tl_first_of_group(input$blocks)[-last]
        syntax <- paste(c(syntax, sprintf("t%d ~~ 1*t%d", fixed, fixed)), collapse = "\n")
    }
    arguments <- list(syntax, data = y, ordered = TRUE, auto.fix.first = FALSE, auto.var = TRUE,
                      parameterization = "theta", estimator = estimator)
    if (model == "uc") arguments$auto.th <- TRUE else arguments$int.lv.free <- TRUE
    if (model %in% c("lmean", "uc") && !is.null(irt$pars))
        arguments$start <- .tl_other_start(input, irt, model)
    fit <- tryCatch(suppressWarnings(do.call(lavaan::lavaan, arguments)), error = function(e) e)
    if (inherits(fit, "error") || !isTRUE(lavaan::lavInspect(fit, "converged")))
        return(list(problem = "not_converged"))
    m <- as.list(lavaan::fitMeasures(fit, c("chisq.scaled", "df.scaled", "baseline.chisq.scaled",
                                            "baseline.df.scaled", "srmr", "npar")))
    if (!is.finite(m$chisq.scaled))
        return(list(problem = "not_identified"))
    out <- list(fit = .tl_corrected_fit(m, input$blocks, nrow(y)), n_free = m$npar, fixed = fixed)
    if (model == "lmean") {
        e <- as.data.frame(suppressWarnings(lavaan::parameterEstimates(fit, level = level)))
        i <- seq_along(input$statements)
        e <- e[match(paste(paste0("t", i), "~1"), paste(e$lhs, e$op)), ]
        block <- vapply(i, function(k) which(rowSums(input$blocks == k) > 0)[1], integer(1))
        out$utilities <- data.frame(
            statement = input$statements, trait = input$traits[input$trait],
            group = .tl_block_groups(input$blocks)[block], block = input$block_no[block],
            reference = i %in% .tl_first_of_group(input$blocks),
            mean = e$est, se = e$se, lower = e$ci.lower, upper = e$ci.upper,
            stringsAsFactors = FALSE)
        out$utilities[out$utilities$reference, c("se", "lower", "upper")] <- NA
    }
    out
}

.tl_other_start <- function(input, irt, model) {
    pairs <- .tl_trait_pairs(length(input$traits))
    i <- seq_along(input$statements)
    t <- paste0("t", i)
    row <- function(lhs, op, rhs, est) data.frame(lhs = lhs, op = op, rhs = rhs, est = est)
    a <- matrix(0, nrow(input$pairs), length(i))
    a[cbind(seq_len(nrow(a)), input$pairs$first)] <- 1
    a[cbind(seq_len(nrow(a)), input$pairs$second)] <- -1
    out <- rbind(
        row(paste0("Trait", input$trait), "=~", t, irt$pars$loading),
        row(t, "~~", t, irt$pars$unique),
        row(paste0("Trait", pairs[, 1]), "~~", paste0("Trait", pairs[, 2]), irt$correlation[pairs]))
    if (model == "uc")
        return(rbind(out, row(colnames(input$y), "|", "t1", irt$pars$threshold)))
    # Means by least squares, with the first statement of each group at 0.
    # ES: Medias por mínimos cuadrados, con la primera afirmación de cada grupo en
    # 0.
    free <- setdiff(i, .tl_first_of_group(input$blocks))
    mean <- numeric(length(i))
    mean[free] <- qr.solve(a[, free, drop = FALSE], -irt$pars$threshold)
    rbind(out, row(t, "~1", "", mean))
}

# -----------------------------------------------------------------------------
# .tl_classical()
#
# Classical score: in each block, a statement earns one point for each
# statement it beats, so 0 to k - 1; a reverse-keyed statement earns the points
# the other way round. When a comparison is unknown it counts half a point for
# each of the two. Output: persons x traits, NA without a valid answer in every
# block. It is ipsative (the same sum for every person) only if all the
# statements go in the same direction: see .tl_directions().
# ES: Puntuación clásica: en cada bloque, una afirmación gana un punto
# por cada afirmación a la que supera, así que de 0 a k - 1; una inversa gana los
# puntos al revés. Una comparación sin conocer cuenta medio punto para cada una.
# Salida: personas x rasgos, NA sin una respuesta válida en todos los bloques. Solo
# es ipsativa (la misma suma en todas las personas) si todas las afirmaciones van
# en la misma dirección: vea .tl_directions().
# -----------------------------------------------------------------------------
.tl_classical <- function(input) {
    y <- input$y
    y[is.na(y)] <- 0.5
    out <- matrix(0, nrow(y), length(input$traits), dimnames = list(NULL, input$traits))
    for (side in c("first", "second")) {
        won <- if (side == "first") y else 1 - y
        i <- input$pairs[[side]]
        for (k in seq_along(i)) {
            trait <- input$trait[i[k]]
            out[, trait] <- out[, trait] +
                (if (input$direction[i[k]] > 0) won[, k] else 1 - won[, k])
        }
    }
    out[setdiff(seq_len(nrow(y)), input$used), ] <- NA
    out
}

# -----------------------------------------------------------------------------
# .tl_directions()
#
# Number of comparisons between traits that join statements of the same and of
# opposite direction. In classical scoring, the first give a point to one of the
# two traits and push their correlation down; the second give it to both or to
# neither, and push it up.
# ES: Número de comparaciones entre rasgos que unen afirmaciones de la misma
# dirección y de dirección opuesta. En la puntuación clásica, las primeras dan un
# punto a uno de los dos rasgos y bajan su correlación; las segundas lo dan a los
# dos o a ninguno, y la suben.
# -----------------------------------------------------------------------------
.tl_directions <- function(design) {
    opposite <- design$pairs$opposite[design$pairs$between]
    c(same = sum(!opposite), opposite = sum(opposite))
}

# -----------------------------------------------------------------------------
# .tl_choices()
#
# Proportion of persons who prefer the first statement of each comparison, among
# those whose answer tells it. "extreme" when at least 95 % agree (orientative).
# ES: Proporción de personas que prefiere la primera afirmación de cada
# comparación, entre aquellas cuya respuesta lo dice. "extreme" si coincide al
# menos el 95 % (orientativo).
# -----------------------------------------------------------------------------
.tl_choices <- function(design, answers) {
    y <- do.call(cbind, answers$y)
    n <- colSums(!is.na(y))
    p <- ifelse(n > 0, colMeans(y, na.rm = TRUE), NA)
    data.frame(design$pairs[c("block", "a", "b")], n = n, p = p,
               extreme = !is.na(p) & (p >= 0.95 | p <= 0.05), stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# .tl_block_residuals()
#
# Root mean square of the residual correlations of the comparisons of each block:
# how far the model is from what was observed there.
# ES: Raíz de la media cuadrática de las correlaciones residuales de las
# comparaciones de cada bloque: a qué distancia queda el modelo de lo observado.
# -----------------------------------------------------------------------------
.tl_block_residuals <- function(residuals, block) {
    square <- (residuals$observed - residuals$expected)^2
    numbers <- unique(block)
    data.frame(block = numbers, rms = vapply(numbers, function(b)
        sqrt(mean(square[block[residuals$a] == b | block[residuals$b] == b])), numeric(1)))
}

# -----------------------------------------------------------------------------
# .tl_desirability()
#
# Declared desirability in each block: its range, and whether it is wider than
# `gap`. Blocks with a statement without value are left without range.
# ES: Deseabilidad declarada en cada bloque: su amplitud, y si supera `gap`. Los
# bloques con una afirmación sin valor quedan sin amplitud.
# -----------------------------------------------------------------------------
.tl_desirability <- function(design, values, gap) {
    blocks <- design$blocks[design$usable, , drop = FALSE]
    v <- matrix(values[blocks], nrow(blocks))
    range <- apply(v, 1, function(x) if (anyNA(x)) NA else max(x) - min(x))
    list(range = data.frame(block = design$usable, range = range, wide = !is.na(range) & range > gap),
         points = data.frame(block = rep(design$usable, ncol(blocks)), statement = as.vector(blocks),
                             value = as.vector(v), stringsAsFactors = FALSE))
}
