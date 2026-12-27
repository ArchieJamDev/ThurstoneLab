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
# Answers that leave comparisons unknown, and repeated statements.
# ES: Respuestas que dejan comparaciones sin conocer, y afirmaciones repetidas.
#
# When a person marks only the most preferred statement, or the most and the
# least preferred of four, some comparisons stay unknown. Which ones depends on
# the answer itself, so estimating with the gaps is biased (Brown &
# Maydeu-Olivares, 2012). The module completes the orders by multiple
# imputation: it draws them from the model, given what each person did answer,
# estimates each completed data set and pools the results (Rubin's rules).
# ES: Cuando una persona marca solo la afirmación preferida, o la más y la menos
# preferida de cuatro, quedan comparaciones sin conocer. Cuáles, depende de la
# propia respuesta, así que estimar con los huecos está sesgado (Brown y
# Maydeu-Olivares, 2012). El módulo completa los órdenes con imputación múltiple:
# los sortea del modelo, dado lo que cada persona sí respondió, estima cada
# conjunto completado y combina los resultados (reglas de Rubin).
#
# The completions come from one chain, each one starting from the one before, so
# they are not independent: with a single choice, 300 of them can be worth fewer
# than ten. Rubin's rules assume independent imputations. Drawing only distant
# completions would make them independent and throw the rest away; instead, the
# distance at which they become independent is measured from the autocorrelation of
# each parameter (.tl_chain_distance()), and the rules use the number of independent
# completions that the chain is worth, not its length. The chain goes on, up to a
# limit, while that number is small.
# ES: Las compleciones salen de una sola cadena, cada una a partir de la anterior,
# así que no son independientes: con elección única, 300 pueden valer menos que
# diez. Las reglas de Rubin suponen imputaciones independientes. Quedarse solo con
# compleciones distantes las haría independientes y desperdiciaría las demás; en su
# lugar, la distancia a la que dejan de depender se mide con la autocorrelación de
# cada parámetro (.tl_chain_distance()), y las reglas usan el número de compleciones
# independientes a las que equivale la cadena, no su longitud. La cadena sigue, hasta
# un límite, mientras ese número sea pequeño.
#
# validation/partial_formats.R checks bias and coverage with simulated data.
# ES: validation/partial_formats.R comprueba el sesgo y la cobertura con datos
# simulados.
# -----------------------------------------------------------------------------

# Runs `expr` with its own seed and leaves the generator of the session as it was.
# ES: Ejecuta `expr` con su propia semilla y deja el generador de la sesión como
# estaba.
.tl_with_seed <- function(seed, expr) {
    old <- if (exists(".Random.seed", globalenv(), inherits = FALSE))
        get(".Random.seed", globalenv(), inherits = FALSE)
    on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv())
            else assign(".Random.seed", old, envir = globalenv()))
    set.seed(seed)
    expr
}

# Mean utility of each statement of each block, up to a constant per block: the
# least-squares solution from its thresholds.
# ES: Utilidad media de cada afirmación de cada bloque, salvo una constante por
# bloque: la solución de mínimos cuadrados a partir de sus umbrales.
.tl_block_means <- function(threshold, blocks) {
    size <- ncol(blocks)
    combos <- utils::combn(size, 2)
    t(vapply(seq_len(nrow(blocks)), function(b) {
        d <- matrix(0, size, size)
        d[t(combos)] <- -threshold[ncol(combos) * (b - 1) + seq_len(ncol(combos))]
        rowMeans(d - t(d))
    }, numeric(size)))
}

# Normal values between two limits, without losing precision in the tails.
# ES: Valores normales entre dos límites, sin perder precisión en las colas.
.tl_between <- function(mean, sd, lower, upper) {
    a <- (lower - mean) / sd
    b <- (upper - mean) / sd
    flip <- which(a > 0)
    low <- a
    high <- b
    low[flip] <- -b[flip]
    high[flip] <- -a[flip]
    p <- stats::pnorm(low)
    z <- stats::qnorm(p + stats::runif(length(p)) * (stats::pnorm(high) - p))
    z <- pmin(pmax(z, low), high)
    z[flip] <- -z[flip]
    mean + sd * z
}

# -----------------------------------------------------------------------------
# .tl_complete()
#
# One random completion of the unknown comparisons (Gibbs sampling): utilities
# that respect what each person answered, given the traits, and traits given the
# utilities. Each block has its own errors.
# ES: Una compleción al azar de las comparaciones sin conocer (muestreo de
# Gibbs): utilidades que respetan lo que respondió cada persona, dados los
# rasgos, y rasgos dadas las utilidades. Cada bloque tiene sus propios errores.
#
# from - utilities of a previous completion, to go on from them with fewer sweeps.
# ES: from - utilidades de una compleción anterior, para seguir desde ellas con
#   menos vueltas.
#
# Output: list(y = persons x comparisons, without NA; utilities).
# -----------------------------------------------------------------------------
.tl_complete <- function(y, input, pars, correlation, from = NULL, sweeps = 12) {

    blocks <- input$blocks
    size <- ncol(blocks)
    n <- nrow(y)
    combos <- utils::combn(size, 2)
    all_orders <- .tl_orders(size)
    item <- as.vector(t(blocks))
    mean <- as.vector(t(.tl_block_means(pars$threshold, blocks)))
    sd <- sqrt(pars$unique[item])
    slope <- matrix(0, length(item), nrow(correlation))
    slope[cbind(seq_along(item), input$trait[item])] <- pars$loading[item]

    # Any order that agrees with the answer is a valid start.
    # ES: Cualquier orden que concuerde con la respuesta es un inicio válido.
    u <- if (is.null(from)) matrix(0, n, length(item)) else from
    for (b in if (is.null(from)) seq_len(nrow(blocks))) {
        answer <- y[, ncol(combos) * (b - 1) + seq_len(ncol(combos)), drop = FALSE]
        key <- apply(answer, 1, paste, collapse = " ")
        for (one in unique(key)) {
            persons <- which(key == one)
            pattern <- answer[persons[1], ]
            known <- !is.na(pattern)
            fits <- which(colSums(t(all_orders$y[, known, drop = FALSE]) != pattern[known]) == 0)
            chosen <- fits[sample.int(length(fits), length(persons), replace = TRUE)]
            for (place in seq_len(size))
                u[cbind(persons, size * (b - 1) + all_orders$orders[chosen, place])] <-
                    (size + 1) / 2 - place
        }
    }

    weighted <- slope / sd^2
    spread <- solve(solve(correlation) + crossprod(slope, weighted))
    root <- chol(spread)
    for (sweep in seq_len(sweeps)) {
        theta <- (u - rep(mean, each = n)) %*% weighted %*% spread +
            matrix(stats::rnorm(n * ncol(slope)), n) %*% root
        expected <- theta %*% t(slope) + rep(mean, each = n)
        for (b in seq_len(nrow(blocks))) for (k in seq_len(size)) {
            lower <- rep(-Inf, n)
            upper <- rep(Inf, n)
            for (pair in which(combos[1, ] == k | combos[2, ] == k)) {
                first <- combos[1, pair] == k
                rival <- u[, size * (b - 1) + (if (first) combos[2, pair] else combos[1, pair])]
                won <- y[, ncol(combos) * (b - 1) + pair]
                wins <- which(won == first)
                loses <- which(won != first)
                lower[wins] <- pmax(lower[wins], rival[wins])
                upper[loses] <- pmin(upper[loses], rival[loses])
            }
            at <- size * (b - 1) + k
            u[, at] <- .tl_between(expected[, at], sd[at], lower, upper)
        }
    }
    a <- size * (input$pairs$block - 1)
    out <- (u[, a + combos[1, ], drop = FALSE] > u[, a + combos[2, ], drop = FALSE]) * 1
    # What was answered stays as it was.
    # ES: Lo respondido se queda como estaba.
    out[!is.na(y)] <- y[!is.na(y)]
    colnames(out) <- colnames(y)
    list(y = out, utilities = u)
}

# -----------------------------------------------------------------------------
# .tl_fit_partial()
#
# Multiple imputation. A first run of quick estimations moves away from the
# start; then each imputation uses parameters drawn with their uncertainty and is
# estimated again, and all are pooled. lavaan gives the sampling error and the fit
# in some of them, one per round. Fit measures are averages, and
# they are optimistic because the completed part comes from the model itself.
# ES: Imputación múltiple. Una primera serie de estimaciones rápidas se aleja del
# inicio; después, cada imputación usa parámetros sorteados con su
# incertidumbre y se estima de nuevo, y todas se combinan. lavaan da el error
# muestral y el ajuste en algunas de ellas. Las medidas de ajuste son promedios, y son optimistas porque la parte completada sale del
# propio modelo.
# -----------------------------------------------------------------------------
.tl_fit_partial <- function(input, y, estimator, level, checkpoint,
                            rounds = 5, steps = 60, burn_in = 50, seed = 2026,
                            max_rounds = 10, enough = 10) {
    # The linked group of blocks of each statement and of each comparison.
    # ES: El grupo de bloques enlazados de cada afirmación y de cada comparación.
    block_group <- .tl_block_groups(input$blocks)
    groups <- list(
        item = block_group[vapply(seq_along(input$statements), function(i)
            which(rowSums(input$blocks == i) > 0)[1], integer(1))],
        pair = block_group[input$pairs$block])
    chain <- .tl_with_seed(seed, .tl_partial_chain(
        input, y, estimator, checkpoint, groups, rounds, steps, burn_in, max_rounds, enough))
    if (length(chain$fits) < rounds)
        return(list(problems = list(list(code = "not_converged"))))
    pooled <- .tl_partial_pool(input, chain, groups)
    fits <- chain$fits
    average <- function(part) Reduce(`+`, lapply(fits, function(f) unlist(f[[part]]))) / length(fits)
    residuals <- as.data.frame(matrix(average("residuals"), ncol = 2,
                                      dimnames = list(NULL, c("observed", "expected"))))
    out <- .tl_model_tables(input, y, pooled$estimates, as.list(average("measures")), residuals, level)
    out$imputations <- length(chain$draws)
    # What the chain is worth, for the loadings and correlations, and how often a
    # value had to be brought back to its limits.
    # ES: A cuánto equivale la cadena, en cargas y correlaciones, y cada cuánto hubo
    # que devolver un valor a sus límites.
    out$independent <- range(pooled$independent[pooled$estimates$kind %in% c("std", "r")])
    out$limited <- mean(chain$limited)
    # Share of the loadings' uncertainty that comes from the unknown comparisons.
    # ES: Parte de la incertidumbre de las cargas que viene de las comparaciones
    # sin conocer.
    out$missing <- mean(pooled$missing[pooled$estimates$kind == "std"])
    # The proportions of the comparisons come from the completed data.
    # ES: Las proporciones de las comparaciones salen de los datos completados.
    total <- .tl_total_variance(input, out$pars, out$correlation)
    out$thresholds$preferred <- stats::pnorm(-out$pars$threshold / sqrt(total))
    out
}

# The scale of each linked group is fixed by one unique variance, which one
# imputation can make very different from the next. Along the chain and before
# averaging, each group is on the scale where its mean unique variance is 1.
# ES: La escala de cada grupo enlazado la fija una sola varianza única, que
# puede cambiar mucho de una imputación a otra. A lo largo de la cadena y
# antes de promediar, cada grupo está en la escala en la que su varianza única
# media es 1.
.tl_partial_rescale <- function(pars, groups) {
    size <- as.vector(tapply(pars$unique, groups$item, mean))
    pars$loading <- pars$loading / sqrt(size[groups$item])
    pars$unique <- pars$unique / size[groups$item]
    pars$threshold <- pars$threshold / sqrt(size[groups$pair])
    pars
}

# The chain of completions: `rounds` rounds of `steps` completions, and more, up to
# `max_rounds`, while it is worth fewer than `enough` independent completions for
# some standardized loading or correlation. Output: list(fits: one of lavaan per
# round, draws: the parameters of every step after the first ones, limited: whether
# each of those steps had a value brought back to its limits), or NULL when the data
# do not hold the model.
# ES: La cadena de compleciones: `rounds` rondas de `steps` compleciones, y más, hasta
# `max_rounds`, mientras equivalga a menos de `enough` compleciones independientes en
# alguna carga estandarizada o correlación. Salida: list(fits: uno de lavaan por
# ronda, draws: los parámetros de cada paso después de los primeros, limited: si en
# cada uno de esos pasos hubo que devolver un valor a sus límites), o NULL si los
# datos no sostienen el modelo.
#
# The limits: unique variances from 0.1 to 5, with 1 in the first statement of each
# linked group; loadings up to 3 times the root of their unique variance, that is
# 3 / sqrt(10) = .949 standardized; and correlations between traits halved when their
# matrix is almost singular. They work as a prior that gives no weight to
# anything beyond them.
# ES: Los límites: varianzas únicas de 0,1 a 5, con 1 en la primera afirmación de cada
# grupo enlazado; cargas de hasta 3 veces la raíz de su varianza única, es decir
# 3 / sqrt(10) = 0,949 estandarizada; y correlaciones entre rasgos a la mitad cuando
# su matriz es casi singular. Funcionan como una distribución previa que no da peso a
# nada fuera de ellos.
.tl_partial_chain <- function(input, y, estimator, checkpoint, groups, rounds, steps, burn_in,
                              max_rounds = rounds, enough = 0) {
    n <- length(input$statements)
    rescale <- function(pars) .tl_partial_rescale(pars, groups)
    now <- list(loading = 0.7 * input$direction, unique = rep(0.5, n),
                threshold = rep(0, ncol(y)), correlation = diag(length(input$traits)))
    # One quick step: complete, then estimate. An extreme solution is brought
    # back to the possible range, so one unlucky completion cannot stop the
    # chain; if it happens often, the data do not hold the model.
    # ES: Un paso rápido: completar y estimar. Una solución extrema se devuelve
    # al rango posible, para que una compleción desafortunada no detenga la
    # cadena; si ocurre a menudo, los datos no sostienen el modelo.
    usable <- 0
    at_limit <- FALSE
    utilities <- NULL
    next_completion <- function(now) {
        made <- .tl_complete(y, input, now, now$correlation, utilities,
                             if (is.null(utilities)) 12 else 3)
        utilities <<- made$utilities
        made$y
    }
    solution <- NULL
    # The checkpoint goes in every step, and out of the tryCatch(): jamovi stops the run
    # with an error, which must not be taken as a failed step.
    # ES: El punto de control va en cada paso, y fuera del tryCatch(): jamovi detiene el
    # cálculo con un error, que no debe tomarse por un paso fallido.
    quick <- function(now) {
        checkpoint()
        complete <- next_completion(now)
        found <- tryCatch(.tl_start(.tl_tetrachoric(complete), input, solution),
                          error = function(e) NULL)
        if (is.null(found))
            return(now)
        usable <<- usable + found$usable
        unique <- pmin(pmax(found$unique, 0.1), 5)
        limit <- 3 * sqrt(unique)
        loading <- found$loading * sqrt(unique / pmax(found$unique, 0.1))
        singular <- min(eigen(found$correlation, TRUE, TRUE)$values) < 0.02
        at_limit <<- singular || any(unique != found$unique | abs(loading) > limit)
        found$loading <- pmin(pmax(loading, -limit), limit)
        found$unique <- unique
        if (singular)
            found$correlation <- stats::cov2cor(found$correlation + diag(nrow(found$correlation)))
        solution <<- found
        found$threshold <- .tl_start_thresholds(complete, input, found)
        rescale(found)
    }
    for (step in seq_len(burn_in))
        now <- quick(now)
    if (usable < burn_in / 3)
        return(NULL)

    # The covariance of the parameters comes from lavaan, once per round: it
    # hardly changes from one completion to the next.
    # ES: La covarianza de los parámetros viene de lavaan, una vez por ronda:
    # apenas cambia de una compleción a otra.
    fits <- list()
    draws <- list()
    limited <- logical(0)
    for (attempt in seq_len(3 * max_rounds)) {
        checkpoint()
        complete <- next_completion(now)
        fit <- .tl_estimate(input, complete, estimator, cold = FALSE)
        if (is.null(fit$estimates) || any(!is.finite(fit$estimates$se))) {
            now <- quick(now)
            next
        }
        fits[[length(fits) + 1]] <- fit
        size <- as.vector(tapply(fit$estimates$est[fit$estimates$kind == "unique"],
                                 groups$item, mean))
        change <- c(1 / sqrt(size[groups$item]), 1 / size[groups$item], 1 / sqrt(size[groups$pair]),
                    rep(1, choose(length(input$traits), 2)))
        root <- .tl_root(fit$covariance * outer(change, change))
        for (step in seq_len(steps)) {
            now <- quick(rescale(.tl_draw(root, now, input)))
            draws[[length(draws) + 1]] <- now
            limited[length(draws)] <- at_limit
        }
        if (length(fits) == max_rounds ||
            (length(fits) >= rounds && min(.tl_chain_worth(draws)) >= enough))
            break
    }
    list(fits = fits, draws = draws, limited = limited)
}

# Independent completions that a chain is worth, for each standardized loading and
# correlation. ES: Compleciones independientes a las que equivale una cadena, para
# cada carga estandarizada y cada correlación.
.tl_chain_worth <- function(draws) {
    values <- vapply(draws, function(d) c(d$loading / sqrt(d$loading^2 + d$unique),
                                          d$correlation[upper.tri(d$correlation)]),
                     numeric(length(draws[[1]]$loading) + choose(ncol(draws[[1]]$correlation), 2)))
    length(draws) / apply(values, 1, .tl_chain_distance)
}

# Steps between two completions that count as independent: the integrated
# autocorrelation time, 1 + 2 * the sum of the autocorrelations. The sum stops where
# the sum of two consecutive ones is no longer positive, because beyond that there is
# only noise (initial positive sequence; Geyer, 1992). Never less than 1.
# ES: Pasos entre dos compleciones que cuentan como independientes: el tiempo de
# autocorrelación integrado, 1 + 2 * la suma de las autocorrelaciones. La suma se
# detiene donde la de dos consecutivas deja de ser positiva, porque más allá solo hay
# ruido (secuencia positiva inicial; Geyer, 1992). Nunca menos de 1.
.tl_chain_distance <- function(x) {
    if (length(x) < 8 || stats::var(x) < 1e-20)
        return(1)
    r <- stats::acf(x, lag.max = length(x) %/% 2, plot = FALSE)$acf[, 1, 1]
    pair <- r[seq(1, length(r) - 1, 2)] + r[seq(2, length(r), 2)]
    end <- which(pair <= 0)[1]
    if (!is.na(end))
        pair <- pair[seq_len(end - 1)]
    max(1, 2 * sum(pair) - 1)
}

# One estimate per parameter: the average of the chain, with the error within a
# completion and among them. Rubin's rules, with the number of independent
# completions that the chain is worth for that parameter in place of the number of
# completions. The variance among dependent completions falls short, because they
# stay close to each other, and is corrected with the same number.
# Output: list(estimates, missing: share of the error of each parameter that comes
# from the unknown comparisons, independent: that number for each parameter).
# ES: Una estimación por parámetro: la media de la cadena, con el error dentro de una
# compleción y entre ellas. Son las reglas de Rubin, con el número de compleciones
# independientes a las que equivale la cadena en ese parámetro en lugar del número de
# compleciones. La varianza entre compleciones dependientes se queda corta, porque
# están cerca unas de otras, y se corrige con el mismo número.
# Salida: list(estimates, missing: parte del error de cada parámetro que viene de las
# comparaciones sin conocer, independent: ese número para cada parámetro).
.tl_partial_pool <- function(input, chain, groups) {
    fits <- chain$fits
    draws <- chain$draws
    pairs <- .tl_trait_pairs(length(input$traits))
    as_estimates <- function(d) {
        std <- d$loading / sqrt(d$loading^2 + d$unique)
        turn <- .tl_trait_signs(std, input$trait, input$direction)
        c(d$loading * turn[input$trait], d$unique, std * turn[input$trait], d$threshold,
          d$correlation[pairs] * turn[pairs[, 1]] * turn[pairs[, 2]])
    }
    kind <- fits[[1]]$estimates$kind
    scaled <- function(unique) function(value) {
        size <- as.vector(tapply(unique, groups$item, mean))
        value[kind == "loading"] <- value[kind == "loading"] / sqrt(size[groups$item])
        value[kind == "threshold"] <- value[kind == "threshold"] /
            sqrt(size[groups$pair])
        value[kind == "unique"] <- value[kind == "unique"] / size[groups$item]
        value
    }
    est <- vapply(draws, function(d) scaled(d$unique)(as_estimates(d)), numeric(length(kind)))
    within <- rowMeans(vapply(fits, function(f)
        scaled(f$estimates$est[kind == "unique"])(f$estimates$se)^2, numeric(length(kind))))
    # At least two: a variance needs them. ES: Al menos dos: una varianza las necesita.
    worth <- pmax(length(draws) / apply(est, 1, .tl_chain_distance), 2)
    among <- rowMeans((est - rowMeans(est))^2) / (1 - 1 / worth) * (1 + 1 / worth)
    estimates <- data.frame(kind = fits[[1]]$estimates$kind, est = rowMeans(est),
                            se = sqrt(within + among),
                            df = (worth - 1) * (1 + within / pmax(among, 1e-12))^2)
    # Back to the usual scale: the first unique variance of each group is 1.
    # ES: De vuelta a la escala habitual: la primera varianza única de cada grupo
    # es 1.
    first <- estimates$est[kind == "unique"][.tl_first_of_group(input$blocks)][groups$item]
    back <- scaled(first)
    estimates$est <- back(estimates$est)
    estimates$se <- back(estimates$se)
    list(estimates = estimates, missing = among / (within + among),
         independent = worth)
}

# Square root of a covariance matrix that may lack some dimension.
# ES: Raíz cuadrada de una matriz de covarianza a la que puede faltarle alguna
# dimensión.
.tl_root <- function(v) {
    e <- eigen(v, symmetric = TRUE)
    e$vectors %*% (sqrt(pmax(e$values, 0)) * t(e$vectors))
}

# Parameters drawn from their sampling distribution around the last quick
# solution; impossible draws are repeated.
# ES: Parámetros sorteados de su distribución muestral alrededor de la última
# solución rápida; los sorteos imposibles se repiten.
.tl_draw <- function(root, now, input) {
    center <- c(now$loading, now$unique, now$threshold,
                now$correlation[.tl_trait_pairs(length(input$traits))])
    n <- length(now$loading)
    for (try in 1:20) {
        x <- center + as.vector(root %*% stats::rnorm(length(center)))
        unique <- x[n + seq_len(n)]
        correlation <- diag(length(input$traits))
        pairs <- .tl_trait_pairs(length(input$traits))
        r <- x[-seq_len(2 * n + length(now$threshold))]
        correlation[pairs] <- correlation[pairs[, 2:1, drop = FALSE]] <- r
        if (all(unique > 0.05 & unique < 20) && min(eigen(correlation, TRUE, TRUE)$values) > 0.01)
            return(list(loading = x[seq_len(n)], unique = unique,
                        threshold = x[2 * n + seq_along(now$threshold)], correlation = correlation))
    }
    now
}

# Variance of each difference of utility, and thresholds that give the observed
# proportions.
# ES: Varianza de cada diferencia de utilidad, y umbrales que dan las proporciones
# observadas.
.tl_total_variance <- function(input, pars, correlation) {
    first <- input$pairs$first
    second <- input$pairs$second
    pars$loading[first]^2 + pars$loading[second]^2 -
        2 * pars$loading[first] * pars$loading[second] *
            correlation[cbind(input$trait[first], input$trait[second])] +
        pars$unique[first] + pars$unique[second]
}
.tl_start_thresholds <- function(y, input, start) {
    p <- pmin(pmax(colMeans(y), 0.5 / nrow(y)), 1 - 0.5 / nrow(y))
    -stats::qnorm(p) * sqrt(.tl_total_variance(input, start, start$correlation))
}

# -----------------------------------------------------------------------------
# .tl_simulate()
#
# Persons simulated from the estimated model, with one utility per statement:
# their traits and all their comparisons.
# ES: Personas simuladas a partir del modelo estimado, con una utilidad por
# afirmación: sus rasgos y todas sus comparaciones.
# -----------------------------------------------------------------------------
.tl_simulate <- function(n, input, pars, correlation) {
    theta <- matrix(stats::rnorm(n * ncol(correlation)), n) %*% chol(correlation)
    # One mean per statement, by least squares over all its comparisons.
    # ES: Una media por afirmación, por mínimos cuadrados con todas sus
    # comparaciones.
    a <- matrix(0, nrow(input$pairs), length(pars$loading))
    a[cbind(seq_len(nrow(a)), input$pairs$first)] <- 1
    a[cbind(seq_len(nrow(a)), input$pairs$second)] <- -1
    mean <- as.vector(solve(crossprod(a) + diag(1e-6, ncol(a)), crossprod(a, -pars$threshold)))
    u <- sweep(theta[, pars$trait, drop = FALSE], 2, pars$loading, `*`) +
        matrix(stats::rnorm(n * length(mean)), n) * rep(sqrt(pars$unique), each = n) +
        rep(mean, each = n)
    list(theta = theta,
         y = (u[, input$pairs$first, drop = FALSE] > u[, input$pairs$second, drop = FALSE]) * 1)
}

# -----------------------------------------------------------------------------
# .tl_linked_factor()
#
# Correction of the standard errors in a design with repeated statements. The
# scores treat the blocks as independent given the traits, but a statement
# brings the same error to all its blocks, so the errors of the scores come out
# too small. The factor, one per trait, is how much larger the real errors are
# in 2000 persons simulated from the model.
# ES: Corrección de los errores estándar en un diseño con afirmaciones repetidas.
# Las puntuaciones tratan los bloques como independientes dados los rasgos, pero
# una afirmación lleva el mismo error a todos sus bloques, así que los errores de
# las puntuaciones salen demasiado pequeños. El factor, uno por rasgo, es cuánto
# mayores son los errores reales en 2000 personas simuladas con el modelo.
# -----------------------------------------------------------------------------
.tl_linked_factor <- function(input, pars, correlation, checkpoint = function() NULL,
                              n = 2000, seed = 2026) {
    known <- !is.na(input$y[input$used, , drop = FALSE])
    persons <- .tl_with_seed(seed, {
        simulated <- .tl_simulate(n, input, pars, correlation)
        simulated
    })
    if (any(!known))
        persons$y <- .tl_forget(persons$y, input)
    s <- .tl_scores(persons$y, input$blocks, pars, correlation, checkpoint)
    z <- (s$score - persons$theta) / s$se
    pmax(1, sqrt(colMeans(z^2, na.rm = TRUE)))
}

# Complete comparisons as the format of the data would have left them.
# ES: Comparaciones completas tal como las habría dejado el formato de los datos.
.tl_forget <- function(y, input) {
    size <- ncol(input$blocks)
    combos <- utils::combn(size, 2)
    for (b in seq_len(nrow(input$blocks))) {
        columns <- ncol(combos) * (b - 1) + seq_len(ncol(combos))
        wins <- vapply(seq_len(size), function(k)
            rowSums(y[, columns[combos[1, ] == k], drop = FALSE]) +
                rowSums(1 - y[, columns[combos[2, ] == k], drop = FALSE]), numeric(nrow(y)))
        marked <- matrix(wins == size - 1, nrow(y))
        if (input$format == "best_worst")
            marked <- marked | wins == 0
        known <- marked[, combos[1, ], drop = FALSE] | marked[, combos[2, ], drop = FALSE]
        y[, columns][!known] <- NA
    }
    y
}
