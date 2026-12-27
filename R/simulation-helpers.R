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
# Simulation of a forced-choice design before collecting data.
# ES: Simulación de un diseño de elección forzada antes de recoger datos.
#
# Persons are simulated from assumed parameters, their choices are estimated with
# the model of the module, and the estimates are compared with the values assumed.
# Everything here is plain R on plain data.
# ES: Se simulan personas a partir de parámetros supuestos, se estiman sus
# elecciones con el modelo del módulo y las estimaciones se comparan con los
# valores supuestos. Todo aquí es R simple sobre datos simples.
#
# lavaan takes seconds in each sample, and a plan needs hundreds. The solution of
# ULSMV is the unweighted least-squares one that .tl_start() already finds, and its
# standard errors have a closed form (.tl_quick_errors()), so the simulation gives
# the same estimates and errors without lavaan. validation/simulation_equivalence.R
# compares them. The fit of the model is not computed: the simulated persons follow
# the model, so it would always be good.
# ES: lavaan tarda segundos en cada muestra, y un plan necesita cientos. La
# solución de ULSMV es la de mínimos cuadrados no ponderados que .tl_start() ya
# encuentra, y sus errores estándar tienen forma cerrada (.tl_quick_errors()), así
# que la simulación da las mismas estimaciones y errores sin lavaan.
# validation/simulation_equivalence.R las compara. El ajuste no se calcula: las
# personas simuladas siguen el modelo, así que siempre sería bueno.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_regular_design()
#
# A design with the same number of statements in every block, as the text that the
# analysis of forced choice reads. The traits of each block are those used least so
# far, among them the ones that met least. The reverse-keyed statements are spread
# over the blocks and the traits, and every block keeps a positive one.
# ES: Un diseño con el mismo número de afirmaciones en todos los bloques, como el
# texto que lee el análisis de elección forzada. Los rasgos de cada bloque son los
# menos usados hasta ese momento y, entre ellos, los que menos se han encontrado.
# Las afirmaciones inversas se reparten entre los bloques y los rasgos, y cada
# bloque conserva una positiva.
#
# Input: reverse - proportion of reverse-keyed statements; links - extra blocks
#   made of statements that other blocks already have.
# ES: Entrada: reverse - proporción de afirmaciones inversas; links - bloques
#   adicionales hechos con afirmaciones que ya tienen otros bloques.
# Output: list(text, trait, direction, blocks).
# -----------------------------------------------------------------------------
.tl_regular_design <- function(n_traits, n_blocks, size, reverse = 1 / 3, links = 0,
                               labels = NULL) {
    n_own <- min(size, n_traits)
    combos <- utils::combn(n_traits, n_own)
    used <- numeric(n_traits)
    met <- matrix(0, n_traits, n_traits)
    trait <- integer(0)
    for (b in seq_len(n_blocks)) {
        load <- colSums(matrix(used[combos], n_own))
        seen <- apply(combos, 2, function(k) sum(met[k, k]^2))
        own <- combos[, order(load, seen)[1]]
        # Fewer traits than places: the ones used least come twice.
        # ES: Menos rasgos que lugares: los menos usados aparecen dos veces.
        own <- c(own, order(used)[seq_len(size - n_own)])
        # The order inside the block turns, so no trait is always the first.
        # ES: El orden dentro del bloque gira, así que ningún rasgo va siempre
        # primero.
        own <- own[(seq_len(size) + b - 2) %% size + 1]
        used <- used + tabulate(own, n_traits)
        met[own, own] <- met[own, own] + 1
        trait <- c(trait, own)
    }
    n <- n_blocks * size
    block <- rep(seq_len(n_blocks), each = size)
    direction <- rep(1L, n)
    for (k in seq_len(min(round(reverse * n), n_blocks * (size - 1)))) {
        in_block <- tapply(direction < 0, block, sum)
        in_trait <- tapply(direction < 0, factor(trait, seq_len(n_traits)), sum)
        open <- which(direction > 0 & in_block[block] == min(in_block))
        place <- (open - 1) %% size
        turn <- (place - block[open]) %% size
        direction[open[order(in_trait[trait[open]], turn)[1]]] <- -1L
    }
    blocks <- matrix(seq_len(n), n_blocks, byrow = TRUE)
    # Each extra block takes one statement from each of `size` consecutive blocks
    # and starts at the last one of the extra block before it, so they form a chain.
    # ES: Cada bloque adicional toma una afirmación de cada uno de `size` bloques
    # consecutivos y empieza en el último del bloque adicional anterior, así que
    # forman una cadena.
    times <- numeric(n)
    for (k in seq_len(links)) {
        from <- ((k - 1) * (size - 1) + seq_len(size) - 1) %% n_blocks + 1
        row <- integer(0)
        for (b in from) {
            can <- setdiff(blocks[b, ], row)
            row <- c(row, can[order(trait[can] %in% trait[row], times[can])[1]])
        }
        times[row] <- times[row] + 1
        blocks <- rbind(blocks, row, deparse.level = 0)
    }
    if (is.null(labels))
        labels <- LETTERS[seq_len(n_traits)]
    number <- integer(n)
    for (k in seq_len(n_traits))
        number[trait == k] <- seq_len(sum(trait == k))
    name <- paste0(labels[trait], number)
    lines <- vapply(seq_len(n_traits), function(k) {
        own <- trait == k
        paste0(labels[k], ": ", paste0(ifelse(direction[own] < 0, "-", ""), name[own],
                                       collapse = ", "))
    }, character(1))
    list(text = paste(c(lines, apply(blocks, 1, function(b) paste(name[b], collapse = ", "))),
                      collapse = "\n"),
         trait = trait, direction = direction, blocks = blocks)
}

# -----------------------------------------------------------------------------
# .tl_plan()
#
# The assumed parameters of a design (.tl_design()), and the `input` that the
# estimation reads (.tl_model_input()) without answers yet.
# ES: Los parámetros supuestos de un diseño (.tl_design()), y el `input` que lee la
# estimación (.tl_model_input()), todavía sin respuestas.
#
# Every statement has a unique variance of 1. The model fixes it at 1 in blocks of
# two, so with any other value the standardized loadings that it estimates would not
# be the ones assumed.
# ES: Toda afirmación tiene varianza única 1. El modelo la fija en 1 en los bloques
# de dos, así que con cualquier otro valor las cargas estandarizadas que estima no
# serían las supuestas.
#
# loadings - lowest and highest standardized loading, without sign; attraction -
#   largest distance of the mean utility of a statement from the average.
# ES: loadings - carga estandarizada más baja y más alta, sin signo; attraction -
#   mayor distancia de la utilidad media de una afirmación al promedio.
# -----------------------------------------------------------------------------
.tl_plan <- function(design, loadings = c(0.45, 0.85), r = 0, attraction = 1, seed = 2026) {
    named <- design$blocks[design$usable, , drop = FALSE]
    statements <- unique(as.vector(t(named)))
    at <- match(statements, design$statements$statement)
    traits <- design$traits[design$traits %in% design$statements$trait[at]]
    blocks <- matrix(apply(matrix(match(named, statements), nrow(named)), 1, sort),
                     nrow(named), byrow = TRUE)
    pairs <- .tl_pair_numbers(blocks)
    direction <- design$statements$direction[at]
    n <- length(statements)
    # Evenly spaced and shuffled: the design does not depend on a lucky draw.
    # ES: A distancias iguales y en orden al azar: el diseño no depende de un sorteo
    # afortunado.
    drawn <- .tl_with_seed(seed, list(
        std = seq(loadings[1], loadings[2], length.out = n)[sample.int(n)],
        mean = seq(-attraction, attraction, length.out = n)[sample.int(n)]))
    std <- drawn$std * direction
    pars <- list(loading = std / sqrt(1 - std^2), unique = rep(1, n),
                 trait = match(design$statements$trait[at], traits),
                 threshold = drawn$mean[pairs$second] - drawn$mean[pairs$first])
    correlation <- matrix(r, length(traits), length(traits))
    diag(correlation) <- 1
    list(input = list(statements = statements, block_no = design$usable, traits = traits,
                      trait = pars$trait, direction = direction, blocks = blocks, pairs = pairs,
                      partial = FALSE, format = "ranks"),
         pars = pars, std = std, mean = drawn$mean, correlation = correlation)
}

# -----------------------------------------------------------------------------
# .tl_quick_errors()
#
# Covariance of the least-squares estimates, with the persons' contributions to
# each correlation between comparisons (the robust errors of ULSMV in lavaan).
# ES: Covarianza de las estimaciones por mínimos cuadrados, con la aportación de
# cada persona a cada correlación entre comparaciones (los errores robustos de ULSMV
# en lavaan).
#
# Input: y - persons x comparisons; r - .tl_tetrachoric(y); slopes - from
#   .tl_start().
# -----------------------------------------------------------------------------
.tl_quick_errors <- function(y, r, slopes) {
    influence <- .tl_quick_influence(y, r, slopes)
    if (!is.null(influence))
        crossprod(influence) / (nrow(y) * (nrow(y) - 1))
}

# The contribution of each person to each estimate: persons x parameters.
# ES: La aportación de cada persona a cada estimación: personas x parámetros.
.tl_quick_influence <- function(y, r, slopes) {
    n <- nrow(y)
    p <- colMeans(y)
    cut <- stats::qnorm(p)
    index <- which(lower.tri(r), arr.ind = TRUE)
    i <- index[, 1]
    j <- index[, 2]
    rho <- pmin(pmax(r[index], -0.9999), 0.9999)
    spread <- sqrt(1 - rho^2)
    density <- exp(-(cut[i]^2 - 2 * rho * cut[i] * cut[j] + cut[j]^2) / (2 * spread^2)) /
        (2 * pi * spread)
    joint <- (crossprod(y) / n)[index]
    weight <- tryCatch(slopes %*% solve(crossprod(slopes)), error = function(e) NULL)
    if (is.null(weight))
        return(NULL)
    weight <- weight / density
    # Sum over the pairs of (y_i y_j - p_ij - y_i's and y_j's part) * weight, one
    # parameter at a time, without the persons x pairs matrix.
    # ES: Suma sobre los pares de (y_i y_j - p_ij - la parte de y_i y de y_j) *
    # weight, parámetro a parámetro, sin la matriz de personas x pares.
    by_i <- stats::pnorm((cut[j] - rho * cut[i]) / spread)
    by_j <- stats::pnorm((cut[i] - rho * cut[j]) / spread)
    centered <- sweep(y, 2, p)
    m <- ncol(y)
    vapply(seq_len(ncol(weight)), function(q) {
        w <- matrix(0, m, m)
        w[index] <- weight[, q]
        linear <- numeric(m) +
            rowsum(c(weight[, q] * by_i, weight[, q] * by_j), c(i, j))[, 1]
        rowSums((y %*% w) * y) - sum(joint * weight[, q]) - as.vector(centered %*% linear)
    }, numeric(n))
}

# -----------------------------------------------------------------------------
# .tl_quick_fit()
#
# .tl_fit_model() without lavaan, for complete comparisons: the same tables of
# loadings and correlations, the same unique variances kept above zero and the same
# checks of the solution. There is no fit and the thresholds have no error.
# ES: .tl_fit_model() sin lavaan, para comparaciones completas: las mismas tablas de
# cargas y correlaciones, las mismas varianzas únicas mantenidas por encima de cero y
# las mismas comprobaciones de la solución. No hay ajuste y los umbrales no llevan
# error.
#
# Only the first of the starting points of .tl_best_start() is used, which is three
# times faster. Real data may need the others; samples simulated from the model hardly
# ever do: in 1058 samples of 120 to 300 persons and four designs, they gave a solution
# that the first one had missed in 1.4% of the samples of 120 and in 0.1% of the rest.
# ES: Solo se usa el primero de los puntos de partida de .tl_best_start(), lo que es
# tres veces más rápido. Los datos reales pueden necesitar los demás; las muestras
# simuladas con el modelo, casi nunca: en 1058 muestras de 120 a 300 personas y cuatro
# diseños, dieron una solución que el primero no había encontrado en el 1,4 % de las
# muestras de 120 y en el 0,1 % de las demás.
#
# Output: list(loadings, correlations, correlation, pars, held, problems). A sample
#   without solution has only `problems`.
# -----------------------------------------------------------------------------
.tl_quick_fit <- function(input, level = 0.95) {
    y <- input$y
    share <- colMeans(y)
    if (any(share == 0 | share == 1))
        return(list(problems = list(list(code = "constant"))))
    none <- list(problems = list(list(code = "not_converged")))
    r <- .tl_tetrachoric(y)
    held <- rep(NA_real_, length(input$statements))
    from <- list(loading = 0.8 * input$direction, unique = rep(1, length(input$trait)),
                 correlation = diag(length(input$traits)))
    model <- none
    for (round in 1:4) {
        start <- tryCatch(.tl_start(r, input, from, held = held, slopes = TRUE),
                          error = function(e) NULL)
        if (!isTRUE(start$converged))
            return(none)
        covariance <- .tl_quick_errors(y, r, start$slopes)
        if (is.null(covariance))
            return(none)
        model <- .tl_quick_tables(input, share, start, covariance, held, level)
        more <- .tl_near_zero(model)
        if (length(more) == 0)
            break
        held[more] <- 0.05
    }
    model
}

.tl_quick_tables <- function(input, share, start, covariance, held, level) {
    n <- length(input$statements)
    n_free <- length(start$free)
    l <- start$loading
    e <- start$unique
    total <- l^2 + e
    std <- ifelse(total > 0, l / sqrt(abs(total)), NaN)
    # Delta method: the standardized loading depends on the loading and on the
    # unique variance, unless this one is fixed.
    # ES: Método delta: la carga estandarizada depende de la carga y de la varianza
    # única, salvo que esta sea fija.
    slope <- matrix(0, n, ncol(covariance))
    slope[cbind(seq_len(n), seq_len(n))] <- e / abs(total)^1.5
    slope[cbind(start$free, n + seq_len(n_free))] <- (-l / (2 * abs(total)^1.5))[start$free]
    std_se <- sqrt(rowSums((slope %*% covariance) * slope))
    se <- sqrt(diag(covariance))
    unique_se <- numeric(n)
    unique_se[start$free] <- se[n + seq_len(n_free)]
    z <- stats::qnorm(1 - (1 - level) / 2)
    turn <- .tl_trait_signs(std, input$trait, input$direction)
    std <- std * turn[input$trait]
    l <- l * turn[input$trait]
    loadings <- data.frame(
        statement = input$statements, trait = input$traits[input$trait],
        direction = input$direction, loading = l, se = se[seq_len(n)], std = std,
        std_se = std_se, lower = std - z * std_se, upper = std + z * std_se, unique = e,
        unique_se = unique_se, stringsAsFactors = FALSE)
    correlation <- start$correlation * outer(turn, turn)
    # The order of .tl_start(): upper triangle, column by column.
    # ES: El orden de .tl_start(): triángulo superior, columna por columna.
    pairs <- which(upper.tri(correlation), arr.ind = TRUE)
    r_se <- se[n + n_free + seq_len(nrow(pairs))]
    correlations <- data.frame(
        first = input$traits[pairs[, 1]], second = input$traits[pairs[, 2]],
        r = correlation[pairs], se = r_se, lower = correlation[pairs] - z * r_se,
        upper = correlation[pairs] + z * r_se, stringsAsFactors = FALSE)
    a <- l[input$pairs$first]
    b <- l[input$pairs$second]
    i <- input$trait[input$pairs$first]
    j <- input$trait[input$pairs$second]
    total <- a^2 + b^2 - 2 * a * b * correlation[cbind(i, j)] +
        e[input$pairs$first] + e[input$pairs$second]
    list(loadings = loadings, correlations = correlations, correlation = correlation,
         pars = list(loading = l, unique = e, trait = input$trait,
                     threshold = -stats::qnorm(share) * sqrt(pmax(total, 0))),
         held = which(!is.na(held)),
         problems = .tl_solution_problems(loadings, correlations, correlation,
                                          which(!is.na(held))))
}

# -----------------------------------------------------------------------------
# .tl_plan_scores()
#
# Scores of simulated persons, exact to about two decimals: enough next to their
# standard error, and several times faster with blocks of four.
# ES: Puntuaciones de personas simuladas, exactas a unos dos decimales: suficiente
# frente a su error estándar, y varias veces más rápido con bloques de cuatro.
# -----------------------------------------------------------------------------
.tl_plan_scores <- function(y, input, pars, correlation, checkpoint = function() NULL)
    .tl_scores(y, input$blocks, pars, correlation, checkpoint, tolerance = 1e-2, nodes = 16)

# Squared correlation between the score and the true trait: the reliability that
# only a simulation can know.
# ES: Correlación al cuadrado entre la puntuación y el rasgo verdadero: la fiabilidad
# que solo una simulación puede conocer.
.tl_true_reliability <- function(score, theta)
    vapply(seq_len(ncol(theta)), function(k)
        stats::cor(score[, k], theta[, k], use = "complete.obs")^2, numeric(1))

# -----------------------------------------------------------------------------
# .tl_plan_size()
#
# `samples` samples of `n` persons: how many give a solution that can be used, and
# how far their estimates are from the assumed values. The scores come from 100
# persons of each of the first 20 usable samples, scored with the estimates of their
# own sample, as in a real study.
# ES: `samples` muestras de `n` personas: cuántas dan una solución utilizable y a qué
# distancia quedan sus estimaciones de los valores supuestos. Las puntuaciones salen
# de 100 personas de cada una de las primeras 20 muestras utilizables, puntuadas con
# las estimaciones de su propia muestra, como en un estudio real.
#
# Each sample has its own seed, so a size gives the same result whatever the others.
# ES: Cada muestra tiene su propia semilla, así que un tamaño da el mismo resultado
# sean cuales sean los demás.
#
# Output: list(n, samples, stopped: TRUE if it did not get to all of them, usable, held, codes, error, error_low, error_high: typical
#   error (root mean square) of loadings and correlations and its simulation
#   interval; loading, r: list(error, bias, coverage); trait: one row per trait;
#   statement: one row per statement).
# -----------------------------------------------------------------------------
.tl_plan_size <- function(plan, n, samples, seed = 2026, checkpoint = function() NULL) {
    input <- plan$input
    input$used <- seq_len(n)
    input$n_total <- n
    pair <- .tl_trait_pairs(length(input$traits))
    # .tl_quick_fit() lists the correlations by columns of the upper triangle.
    # ES: .tl_quick_fit() da las correlaciones por columnas del triángulo superior.
    true_r <- plan$correlation[upper.tri(plan$correlation)]
    n_scored <- 0
    one <- function(k) {
        checkpoint()
        .tl_with_seed((seed + 7919 * n + k) %% .Machine$integer.max, {
            persons <- .tl_simulate(n, input, plan$pars, plan$correlation)
            input$y <- persons$y
            model <- tryCatch(.tl_quick_fit(input), error = function(e)
                list(problems = list(list(code = "not_converged"))))
            if (length(model$problems) > 0)
                return(list(code = model$problems[[1]]$code))
            l <- model$loadings
            r <- model$correlations
            out <- list(code = "", held = length(model$held) > 0, std = l$std,
                        inside = l$lower <= plan$std & l$upper >= plan$std, r = r$r,
                        r_inside = r$lower <= true_r & r$upper >= true_r)
            if (n_scored < 20) {
                n_scored <<- n_scored + 1
                own <- seq_len(min(100, n))
                s <- .tl_plan_scores(persons$y[own, , drop = FALSE], input, model$pars,
                                     model$correlation)
                out <- c(out, list(score = s$score, se = s$se,
                                   theta = persons$theta[own, , drop = FALSE]))
            }
            out
        })
    }
    # A size that clearly fails is not simulated to the end: its samples are also the
    # slowest ones, because the search goes on without finding a solution.
    # ES: Un tamaño que falla claramente no se simula hasta el final: sus muestras son
    # además las más lentas, porque la búsqueda sigue sin encontrar una solución.
    found <- list()
    for (k in seq_len(samples)) {
        found[[k]] <- one(k)
        good <- sum(vapply(found, `[[`, character(1), "code") == "")
        if (k >= 10 && .tl_wilson(good, k)[2] < 0.5)
            break
    }
    stopped <- k < samples
    samples <- k
    codes <- vapply(found, `[[`, character(1), "code")
    good <- found[codes == ""]
    out <- list(n = n, samples = samples, stopped = stopped, usable = length(good),
                held = sum(vapply(good, `[[`, logical(1), "held")), codes = table(codes[codes != ""]))
    # The error of three samples says nothing about the next one.
    # ES: El error de tres muestras no dice nada de la siguiente.
    if (length(good) < 10)
        return(out)
    stack <- function(name) do.call(rbind, lapply(good, `[[`, name))
    std <- stack("std")
    off <- sweep(std, 2, plan$std)
    r_off <- sweep(stack("r"), 2, true_r)
    sign <- plan$input$direction
    typical <- function(x) sqrt(mean(x^2))
    # The largest of the two typical errors decides, with its simulation interval.
    # ES: Decide el mayor de los dos errores típicos, con su intervalo de simulación.
    each <- list(rowMeans(off^2), rowMeans(r_off^2))
    each <- each[[which.max(vapply(each, mean, numeric(1)))]]
    margin <- 1.96 * stats::sd(each) / sqrt(length(each))
    out$error <- sqrt(mean(each))
    out$error_low <- sqrt(max(0, mean(each) - margin))
    out$error_high <- sqrt(mean(each) + margin)
    out$loading <- list(error = typical(off), coverage = mean(stack("inside")),
                        bias = mean(sweep(off, 2, sign, `*`)) / mean(abs(plan$std)))
    out$r <- list(error = typical(r_off), coverage = mean(stack("r_inside")), bias = mean(r_off))
    score <- stack("score")
    se <- stack("se")
    if (any(duplicated(as.vector(input$blocks))))
        se <- sweep(se, 2, .tl_linked_factor(c(input, list(y = matrix(0, 1, nrow(input$pairs)))),
                                             plan$pars, plan$correlation, checkpoint), `*`)
    of <- function(x, k) x[, input$trait == k, drop = FALSE]
    inside <- stack("inside")
    out$trait <- do.call(rbind, lapply(seq_along(input$traits), function(k) data.frame(
        trait = input$traits[k], error = typical(of(off, k)),
        bias = mean(sweep(of(off, k), 2, sign[input$trait == k], `*`)) /
            mean(abs(plan$std[input$trait == k])),
        coverage = mean(of(inside, k)), stringsAsFactors = FALSE)))
    out$trait$reliability <- .tl_true_reliability(score, stack("theta"))
    out$trait$reported <- as.vector(.tl_reliability(list(score = score, se = se)))
    range <- apply(std, 2, stats::quantile, c(0.025, 0.975))
    out$statement <- data.frame(
        statement = input$statements, trait = input$traits[input$trait], true = plan$std,
        mean = colMeans(std), lower = range[1, ], upper = range[2, ], stringsAsFactors = FALSE)
    out
}

# Wilson interval of a proportion.
# ES: Intervalo de Wilson de una proporción.
.tl_wilson <- function(x, n) {
    z <- 1.96
    p <- x / n
    middle <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
    half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
    c(max(0, middle - half), min(1, middle + half))
}

# -----------------------------------------------------------------------------
# .tl_size_verdict()
#
# "enough", "borderline" (the number of samples simulated cannot tell) or the first
# reason why the size is not enough: "usable", "error" or "coverage". The usable
# solutions and the error are the user's; coverage between .91 and .98 follows Muthén
# and Muthén (2002).
# ES: "enough", "borderline" (el número de muestras simuladas no permite decidir) o
# el primer motivo por el que el tamaño no basta. Las soluciones utilizables y el
# error los fija el usuario; la cobertura entre 0,91 y 0,98 sigue a Muthén y Muthén
# (2002).
# -----------------------------------------------------------------------------
.tl_size_verdict <- function(one, usable = 0.95, error = 0.10) {
    interval <- .tl_wilson(one$usable, one$samples)
    if (interval[2] < usable || is.null(one$error))
        return("usable")
    if (one$error_low > error)
        return("error")
    if (one$loading$coverage < 0.91 || one$loading$coverage > 0.98)
        return("coverage")
    if (one$usable / one$samples < usable || one$error_high > error)
        return("borderline")
    "enough"
}

# -----------------------------------------------------------------------------
# .tl_size_advice()
#
# The smallest size that is enough, with every larger one tried also enough. Without
# any, an approximate size from the error of the largest one: it falls with the square
# root of the persons.
# ES: El menor tamaño suficiente, con todos los mayores probados también
# suficientes. Si no hay ninguno, un tamaño aproximado a partir del error del mayor:
# el error baja con la raíz cuadrada de las personas.
#
# Output: list(n, below: largest size tried under it, or NA; guess).
# -----------------------------------------------------------------------------
.tl_size_advice <- function(sizes, verdicts, error) {
    n <- vapply(sizes, `[[`, numeric(1), "n")
    good <- rev(cumprod(rev(verdicts == "enough"))) == 1
    if (any(good)) {
        at <- which(good)[1]
        return(list(n = n[at], below = if (at > 1) n[at - 1] else NA, guess = NA))
    }
    last <- sizes[[length(sizes)]]
    guess <- if (verdicts[length(verdicts)] %in% c("error", "borderline") && last$error_high > error)
        ceiling(last$n * (last$error_high / error)^2 / 50) * 50 else NA
    # The rule fails when the error hardly fell between the last two sizes, and far
    # from what was simulated.
    # ES: La regla falla si el error apenas bajó entre los dos últimos tamaños, y lejos
    # de lo que se simuló.
    before <- if (length(sizes) > 1) sizes[[length(sizes) - 1]]
    if (!is.na(guess) && (guess > 5000 ||
            (!is.null(before$error) && last$error > 0.95 * before$error)))
        guess <- NA
    list(n = NA, below = NA, guess = guess)
}

# -----------------------------------------------------------------------------
# .tl_plan_design()
#
# Reliability that a design can reach: scores of 1000 simulated persons with the
# assumed parameters, that is, without the error of estimating them.
# ES: Fiabilidad que puede alcanzar un diseño: puntuaciones de 1000 personas
# simuladas con los parámetros supuestos, es decir, sin el error de estimarlos.
# -----------------------------------------------------------------------------
.tl_plan_design <- function(plan, seed = 2026, persons = 1000, checkpoint = function() NULL)
    .tl_with_seed(seed, {
        found <- .tl_simulate(persons, plan$input, plan$pars, plan$correlation)
        s <- .tl_plan_scores(found$y, plan$input, plan$pars, plan$correlation, checkpoint)
        .tl_true_reliability(s$score, found$theta)
    })

# How many times longer a questionnaire has to be to go from one reliability to
# another (Spearman-Brown).
# ES: Cuántas veces más largo tiene que ser un cuestionario para pasar de una
# fiabilidad a otra (Spearman-Brown).
.tl_longer <- function(from, to) to / (1 - to) * (1 - from) / from

# -----------------------------------------------------------------------------
# .tl_plan_text()
#
# The design that a text declares, with its assumed parameters.
# ES: El diseño que declara un texto, con sus parámetros supuestos.
#
# assumed - list(loadings, r, attraction, seed), see .tl_plan().
# -----------------------------------------------------------------------------
.tl_plan_text <- function(text, size, assumed, label = "Trait %d") {
    read <- .tl_read_text(text)
    design <- .tl_design(read$traits, read$blocks, label, size)
    list(design = design, unread = read$unread, plan = if (length(design$usable) > 0)
        .tl_plan(design, assumed$loadings, assumed$r, assumed$attraction, assumed$seed))
}

# -----------------------------------------------------------------------------
# .tl_blocks_needed()
#
# Blocks of a regular design for an average reliability of `target`. Each number of
# blocks is simulated: without reverse-keyed statements every new block adds less
# than the one before, and Spearman-Brown alone would promise too much.
# ES: Bloques de un diseño regular para una fiabilidad media de `target`. Cada número
# de bloques se simula: sin afirmaciones inversas cada bloque nuevo añade menos que el
# anterior, y Spearman-Brown solo prometería de más.
#
# Output: list(blocks, reliability), or NULL when it is not reached with 100 blocks.
# -----------------------------------------------------------------------------
.tl_blocks_needed <- function(n_traits, n_blocks, size, reverse, reached, target, assumed,
                              checkpoint = function() NULL) {
    k <- n_blocks
    # The most blocks that stayed below the target and the fewest that reached it: the
    # answer is between both, so the search cannot go back and forth.
    # ES: Los más bloques que quedaron por debajo del objetivo y los menos que lo
    # alcanzaron: la respuesta está entre ambos, así que la búsqueda no va y viene.
    below <- 1
    enough <- list(blocks = Inf, reliability = NA)
    for (step in 1:12) {
        if (round(reached, 2) >= target)
            enough <- list(blocks = k, reliability = reached)
        else
            below <- k
        if (enough$blocks <= max(below + 1, 2) || reached >= target && reached < target + 0.01)
            break
        k <- max(2, ceiling(k * .tl_longer(reached, target)))
        k <- min(max(k, below + 1), enough$blocks - 1)
        if (k > 100)
            return(NULL)
        checkpoint()
        text <- .tl_regular_design(n_traits, k, size, reverse)$text
        reached <- mean(.tl_plan_design(.tl_plan_text(text, size, assumed)$plan, assumed$seed))
    }
    if (is.finite(enough$blocks)) enough
}

# -----------------------------------------------------------------------------
# .tl_design_options()
#
# The designs to compare: the same number of statements in blocks of two, three and
# four, unlinked and with the extra blocks that link them all. Nothing is estimated
# here, so the rows of the table can be created before the calculation.
# ES: Los diseños que se comparan: el mismo número de afirmaciones en bloques de dos,
# tres y cuatro, sin enlazar y con los bloques adicionales que los enlazan todos.
# Aquí no se estima nada, así que las filas de la tabla se pueden crear antes del
# cálculo.
#
# own - the design of the panel when it is declared as text, list(design, plan).
# Output: list of list(design, plan, own: whether it is the one of the panel).
# -----------------------------------------------------------------------------
.tl_design_options <- function(n_traits, n_statements, reverse, assumed, own = NULL) {
    options <- if (!is.null(own)) list(c(own[c("design", "plan")], own = TRUE)) else list()
    for (size in 2:4) {
        # Blocks of two do not identify the model with two traits.
        # ES: Los bloques de dos no identifican el modelo con dos rasgos.
        n_blocks <- round(n_statements / size)
        if (n_blocks < 2 || (size == 2 && n_traits == 2))
            next
        for (links in c(0, ceiling((n_blocks - 1) / (size - 1)))) {
            text <- .tl_regular_design(n_traits, n_blocks, size, reverse, links)$text
            one <- .tl_plan_text(text, size, assumed)
            if (all(one$design$status == "ok") && anyDuplicated(one$plan$input$pairs[-1]) == 0)
                options[[length(options) + 1]] <- c(one[c("design", "plan")], own = FALSE)
        }
    }
    options
}

# -----------------------------------------------------------------------------
# .tl_compare_designs()
#
# Reliability of each design of .tl_design_options() with the assumed parameters, and
# minutes to answer it with the seconds that each block takes.
# ES: Fiabilidad de cada diseño de .tl_design_options() con los parámetros supuestos,
# y minutos de respuesta con los segundos que ocupa cada bloque.
#
# seconds - seconds of a block of two, three and four.
# Output: data.frame(size, own, linked, blocks, comparisons, opposite, minutes,
#   reliability: average of the traits, lowest), in the order of `options`.
# -----------------------------------------------------------------------------
.tl_compare_designs <- function(options, assumed, seconds, checkpoint = function() NULL) {
    do.call(rbind, lapply(options, function(one) {
        checkpoint()
        reached <- .tl_plan_design(one$plan, assumed$seed)
        d <- one$design
        data.frame(size = d$size, own = one$own, linked = any(d$statements$times > 1),
                   blocks = nrow(d$blocks), comparisons = nrow(d$pairs),
                   opposite = .tl_directions(d)[["opposite"]],
                   minutes = nrow(d$blocks) * seconds[d$size - 1] / 60,
                   reliability = mean(reached), lowest = min(reached))
    }))
}

# -----------------------------------------------------------------------------
# .tl_plan_code()
#
# R code that simulates one sample of the plan, between .tl_design_code() and
# .tl_estimation_code(). The three together are run by
# validation/simulation_equivalence.R.
# ES: Código R que simula una muestra del plan, entre .tl_design_code() y
# .tl_estimation_code(). Los tres juntos los ejecuta
# validation/simulation_equivalence.R.
#
# Output: list(code, columns: names of the columns of the answers, or NULL when each
#   statement is its own column).
# -----------------------------------------------------------------------------
.tl_plan_code <- function(plan, design, n, seed) {
    numbers <- function(name, x, digits = 4) paste(strwrap(paste0(
        name, " <- c(", paste(format(round(x, digits), trim = TRUE, drop0trailing = TRUE),
                              collapse = ", "), ")"), width = 62, exdent = 4), collapse = "\n")
    linked <- any(design$statements$times > 1)
    size <- design$size
    columns <- if (linked) paste0(
        "block", rep(seq_along(design$usable), each = size), "_",
        as.vector(t(design$blocks[design$usable, , drop = FALSE])))
    k <- length(plan$input$traits)
    list(columns = columns, code = paste(c(
        "# SYNTHETIC DATA: simulated persons, not evidence of validity",
        sprintf("set.seed(%d)", as.integer(seed)),
        sprintf("n <- %d", as.integer(n)),
        numbers("std_loading", plan$std),
        numbers("mean_utility", plan$mean),
        "loading <- std_loading / sqrt(1 - std_loading^2)  # unique variance 1",
        sprintf("trait_r <- matrix(%s, %d, %d)", format(plan$correlation[2, 1]), k, k),
        "diag(trait_r) <- 1",
        sprintf("theta <- matrix(rnorm(n * %d), n) %%*%% chol(trait_r)", k),
        "utility <- sapply(seq_along(statements), function(i)",
        "    mean_utility[i] + loading[i] * theta[, itf[i]] + rnorm(n))",
        "data <- as.data.frame(do.call(cbind, lapply(seq_len(nrow(block_names)), function(b)",
        "    t(apply(-utility[, match(block_names[b, ], statements)], 1, rank)))))",
        if (linked) "names(data) <- paste0(\"block\", rep(seq_len(nrow(block_names)),"
        else "names(data) <- as.vector(t(block_names))",
        if (linked) "    each = ncol(block_names)), \"_\", as.vector(t(block_names)))",
        "# write.csv(data, \"synthetic.csv\", row.names = FALSE)  # to open it in jamovi"),
        collapse = "\n"))
}
