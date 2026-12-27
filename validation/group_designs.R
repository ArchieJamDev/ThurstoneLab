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
# Comparison between two groups in many designs.
# ES: Comparación entre dos grupos en muchos diseños.
#
# Blocks of two, three and four, two and three traits, 200 and 500 persons per group,
# and none, one or three blocks that work differently at once. For each design:
#   - pairs of groups that can be compared;
#   - false alarms: pairs in which some equal block is flagged (nominal, at most 5%);
#   - detection: changed blocks that are flagged;
#   - coverage of the 95% intervals of the differences in means and of the ratios of
#     standard deviations, and bias of the means;
#   - the tests of equal loadings and of equal thresholds, when nothing differs;
#   - one loading that falls by 60%, in one design with 1000 persons per group;
#   - the same with each group estimated without the solution of all the persons, to
#     see how much starting from it moves the comparison towards invariance.
# ES: Bloques de dos, tres y cuatro, dos y tres rasgos, 200 y 500 personas por grupo, y
# ninguno, uno o tres bloques que funcionan distinto a la vez. Para cada diseño:
# parejas de grupos que se pueden comparar; falsas alarmas, parejas en las que se
# señala algún bloque igual (nominal, como mucho el 5 %); detección, bloques cambiados
# que se señalan; cobertura de los intervalos del 95 % de las diferencias de medias y
# de las razones de desviaciones, y sesgo de las medias; los contrastes de cargas y de
# umbrales iguales cuando nada difiere; una carga que baja un 60 %, en un diseño con 1000
# personas por grupo; y lo mismo con cada grupo
# estimado sin la solución de todas las personas, para ver cuánto acerca a la
# invarianza partir de ella.
#
# lavaan would take hours, so the groups are estimated with the fast estimation of the
# simulation, which part 1 checks against .tl_fit_model() with lavaan, thresholds
# included.
# ES: lavaan tardaría horas, así que los grupos se estiman con la estimación rápida de
# la simulación, que la parte 1 comprueba frente a .tl_fit_model() con lavaan,
# umbrales incluidos.
#
# Blocks of two with two traits are not here: that model is not identified.
# ES: No están los bloques de dos con dos rasgos: ese modelo no está identificado.
#
# Run / Ejecutar: Rscript validation/group_designs.R [pairs of groups per case, 20]
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(ThurstoneLab))
options(width = 160)
helper <- function(name) getFromNamespace(name, "ThurstoneLab")
repetitions <- as.integer(c(commandArgs(TRUE), 20)[1])
cores <- if (.Platform$OS.type == "unix") max(1, parallel::detectCores()) else 1

designs <- list(
    "2 x 15, 3 traits" = list(size = 2, blocks = 15, traits = 3),
    "3 x 10, 2 traits" = list(size = 3, blocks = 10, traits = 2),
    "3 x 10, 3 traits" = list(size = 3, blocks = 10, traits = 3),
    "4 x 8, 2 traits" = list(size = 4, blocks = 8, traits = 2),
    "4 x 8, 3 traits" = list(size = 4, blocks = 8, traits = 3))
true_mean <- c(0.4, -0.3, 0)
true_sd <- c(1.2, 1, 0.9)

# A design with its parameters, always the same for the same name.
# ES: Un diseño con sus parámetros, siempre los mismos para el mismo nombre.
prepare <- function(d) {
    made <- helper(".tl_regular_design")(d$traits, d$blocks, d$size)
    n <- length(made$trait)
    set.seed(1)
    correlation <- matrix(0.3, d$traits, d$traits)
    diag(correlation) <- 1
    pairs <- helper(".tl_pair_numbers")(made$blocks)
    list(input = list(statements = paste0("q", seq_len(n)), block_no = seq_len(d$blocks),
                      traits = LETTERS[seq_len(d$traits)], trait = made$trait,
                      direction = made$direction, blocks = made$blocks, pairs = pairs,
                      partial = FALSE, format = "ranks"),
         loading = stats::runif(n, 0.55, 0.85) * made$direction,
         mean = stats::runif(n, -0.5, 0.5), correlation = correlation)
}

# The answers of `n` persons of one group. ES: Las respuestas de `n` personas de un
# grupo.
answers <- function(p, n, mean, center = 0, spread = 1, loading = p$loading) {
    k <- ncol(p$correlation)
    theta <- matrix(stats::rnorm(k * n), n) %*% chol(p$correlation)
    theta <- sweep(sweep(theta, 2, rep_len(spread, k), `*`), 2, rep_len(center, k), `+`)
    u <- sweep(theta[, p$input$trait], 2, loading, `*`) + rep(mean, each = n) +
        matrix(stats::rnorm(n * length(mean)), n) * rep(sqrt(1 - p$loading^2), each = n)
    y <- (u[, p$input$pairs$first] > u[, p$input$pairs$second]) * 1
    colnames(y) <- paste0("i", p$input$pairs$first, "i", p$input$pairs$second)
    y
}
with_answers <- function(input, y) {
    input$y <- y
    input$used <- seq_len(nrow(y))
    input$n_total <- nrow(y)
    input
}

# .tl_fit_model() without lavaan, with the covariance of the thresholds, which the
# simulation of designs does not need.
# ES: .tl_fit_model() sin lavaan, con la covarianza de los umbrales, que la simulación
# de diseños no necesita.
quick_model <- function(input) {
    y <- input$y
    n <- length(input$statements)
    share <- colMeans(y)
    if (any(share %in% 0:1))
        return(NULL)
    r <- helper(".tl_tetrachoric")(y)
    held <- rep(NA_real_, n)
    held[input$held] <- 0.05
    for (round in 1:4) {
        best <- helper(".tl_best_start")(r, input, held)
        start <- if (!is.null(best))
            tryCatch(helper(".tl_start")(r, input, best, held = held, slopes = TRUE),
                     error = function(e) NULL)
        if (!isTRUE(start$converged))
            return(NULL)
        influence <- helper(".tl_quick_influence")(y, r, start$slopes)
        if (is.null(influence))
            return(NULL)
        by_person <- function(x) crossprod(x) / (nrow(y) * (nrow(y) - 1))
        model <- helper(".tl_quick_tables")(input, share, start, by_person(influence), held, 0.95)
        more <- helper(".tl_near_zero")(model)
        if (length(more) == 0)
            break
        held[more] <- 0.05
    }
    if (length(model$problems) > 0)
        return(NULL)
    # Each threshold is minus the normal quantile of its proportion, times the standard
    # deviation of the comparison, which depends on the other parameters.
    # ES: Cada umbral es menos el cuantil normal de su proporción por la desviación
    # estándar de la comparación, que depende de los demás parámetros.
    pair <- which(upper.tri(start$correlation), arr.ind = TRUE)
    spread <- function(x) {
        unique <- replace(start$unique, start$free, x[n + seq_along(start$free)])
        correlation <- start$correlation
        correlation[pair] <- correlation[pair[, 2:1, drop = FALSE]] <-
            x[n + length(start$free) + seq_len(nrow(pair))]
        sqrt(helper(".tl_total_variance")(input, list(loading = x[seq_len(n)], unique = unique),
                                          correlation))
    }
    x <- c(start$loading, start$unique[start$free], start$correlation[pair])
    slope <- vapply(seq_along(x), function(q) {
        h <- replace(numeric(length(x)), q, 1e-5)
        (spread(x + h) - spread(x - h)) / 2e-5
    }, numeric(ncol(y)))
    cut <- stats::qnorm(share)
    own <- sweep(sweep(y, 2, share), 2, spread(x) / stats::dnorm(cut), `*`)
    threshold <- -own - sweep(influence %*% t(slope), 2, cut, `*`)
    turn <- helper(".tl_trait_signs")(start$loading, input$trait, input$direction)
    all <- matrix(0, nrow(y), 2 * n + ncol(y))
    all[, seq_len(n)] <- sweep(influence[, seq_len(n)], 2, turn[input$trait], `*`)
    all[, n + start$free] <- influence[, n + seq_along(start$free)]
    all[, 2 * n + seq_len(ncol(y))] <- threshold
    model$covariance <- by_person(all)
    model
}

# As .compareGroups() does in the analysis: each group starts from the solution of all
# the persons, if it can be used. ES: Como .compareGroups() en el análisis: cada grupo
# parte de la solución de todas las personas, si se puede usar.
compare <- function(input, first, second, joint = TRUE) {
    if (joint) {
        all <- quick_model(with_answers(input, rbind(first, second)))
        if (!is.null(all)) {
            input$held <- all$held
            input$start <- c(all$pars[c("loading", "unique")], list(correlation = all$correlation))
        }
    }
    values <- lapply(list(first, second), function(y) {
        own <- with_answers(input, y)
        model <- quick_model(own)
        if (!is.null(model)) helper(".tl_group_values")(model, own)
    })
    if (any(vapply(values, is.null, logical(1))))
        return(NULL)
    tryCatch(helper(".tl_compare_groups")(values[[1]], values[[2]], input),
             error = function(e) NULL)
}

# --- 1. The fast estimation against lavaan --------------------------------------
cat("1. Largest difference with the estimation of the module (lavaan)\n")
agree <- unlist(parallel::mclapply(names(designs), function(name) {
    p <- prepare(designs[[name]])
    set.seed(7)
    input <- with_answers(p$input, answers(p, 500, p$mean))
    quick <- quick_model(input)
    slow <- helper(".tl_fit_model")(input)
    stopifnot(!is.null(quick), length(slow$problems) == 0)
    k <- seq_len(nrow(quick$covariance))
    error <- c(value = max(abs(unlist(quick$pars) - unlist(slow$pars))),
               se = max(abs(sqrt(diag(quick$covariance)) - sqrt(diag(slow$covariance)[k]))))
    cat(sprintf("%-18s parameters %.1e, standard errors %.1e\n", name, error[1], error[2]))
    all(error < 1e-3)
}, mc.cores = cores))
stopifnot(length(agree) == length(designs), agree %in% TRUE)

# --- 2. False alarms, detection and coverage ------------------------------------
# loading - the loading of that statement falls by 60%, instead of its attraction going
#   up. Its unique variance does not change.
# ES: loading - la carga de esa afirmación baja un 60 %, en lugar de subir su atractivo.
#   Su varianza única no cambia.
one_pair <- function(p, n, changed, seed, loading = FALSE) {
    set.seed(seed)
    k <- length(p$input$traits)
    # One statement of each changed block becomes more attractive in the second group.
    # ES: Una afirmación de cada bloque cambiado resulta más atractiva en el segundo
    # grupo.
    moved <- p$mean
    rows <- 3 * seq_len(changed) - 1
    at <- p$input$blocks[cbind(rows, rep_len(seq_len(ncol(p$input$blocks)), changed))]
    weaker <- p$loading
    if (loading) weaker[at] <- 0.4 * weaker[at] else moved[at] <- moved[at] + 0.5
    first <- answers(p, n, p$mean)
    second <- answers(p, n, moved, true_mean, true_sd, weaker)
    describe <- function(found) {
        if (is.null(found))
            return(c(usable = 0, rep(NA, 8)))
        i <- found$impact
        z <- stats::qnorm(0.975)
        c(usable = 1, false_alarm = any(!found$flagged %in% rows),
          detected = if (changed > 0) mean(rows %in% found$flagged) else NA,
          means = mean(abs(i$difference - true_mean[seq_len(k)]) < z * i$se),
          sds = mean(abs(i$sd - true_sd[seq_len(k)]) < z * i$sd_se),
          bias = mean((i$difference - true_mean[seq_len(k)]) * c(1, -1, 1)[seq_len(k)]),
          first = i$difference[1],
          unequal = stats::setNames(found$levels$p < 0.05, found$levels$level))
    }
    c(joint = describe(compare(p$input, first, second)),
      own = describe(compare(p$input, first, second, joint = FALSE)))
}
cases <- expand.grid(changed = c(0, 1, 3), n = c(200, 500), design = names(designs),
                     stringsAsFactors = FALSE)
jobs <- expand.grid(k = seq_len(repetitions), case = seq_len(nrow(cases)))
prepared <- lapply(designs, prepare)
found <- parallel::mclapply(seq_len(nrow(jobs)), function(j) {
    case <- cases[jobs$case[j], ]
    one_pair(prepared[[case$design]], case$n, case$changed, 1000 * jobs$case[j] + jobs$k[j])
}, mc.cores = cores)
stopifnot(vapply(found, is.numeric, logical(1)))
found <- do.call(rbind, found)

columns <- c("usable", "false_alarm", "detected", "means", "sds", "bias")
part <- function(rows, which = "joint", names = columns)
    found[rows, paste0(which, ".", names), drop = FALSE]
table <- do.call(rbind, lapply(seq_len(nrow(cases)), function(i)
    100 * colMeans(part(jobs$case == i), na.rm = TRUE)))
colnames(table) <- c("usable", "false_alarm", "detected", "cover_mean", "cover_sd", "bias")
table[, "bias"] <- table[, "bias"] / 100
cat(sprintf("\n2. %d pairs of groups per case; percentages, except the bias\n", repetitions))
print(cbind(cases[c("design", "n", "changed")], round(table, 2)), row.names = FALSE)

cat("\nEvery design together\n")
for (n in c(200, 500)) for (changed in c(0, 1, 3)) {
    rows <- cases$n[jobs$case] == n & cases$changed[jobs$case] == changed
    m <- 100 * colMeans(part(rows), na.rm = TRUE)
    cat(sprintf(paste("%d persons, %d changed: usable %.1f%%, false alarms %.1f%%, detected %s,",
                      "coverage of means %.1f%% and SDs %.1f%%, bias of the means %.3f\n"),
                n, changed, m[1], m[2], if (changed > 0) sprintf("%.1f%%", m[3]) else "-",
                m[4], m[5], m[6] / 100))
}
equal <- cases$changed[jobs$case] == 0
for (n in c(200, 500)) {
    rows <- equal & cases$n[jobs$case] == n
    p <- 100 * colMeans(part(rows, names = c("unequal.loadings", "unequal.thresholds")), na.rm = TRUE)
    cat(sprintf("%d persons, 0 changed: equal loadings rejected in %.1f%%, equal thresholds in %.1f%%\n",
                n, p[1], p[2]))
}

# --- 3. What starting from the solution of all the persons changes ---------------
both <- found[, "joint.usable"] == 1 & found[, "own.usable"] == 1
moved <- abs(found[, "joint.first"] - found[, "own.first"])[both]
cat(sprintf(paste("\n3. Starting from the solution of all the persons: %d more pairs and %d fewer of %d;",
                  "difference in the first trait changed by more than .001 in %d of the %d",
                  "that both could compare, at most by %.3f\n"),
            sum(found[, "joint.usable"] > found[, "own.usable"]),
            sum(found[, "joint.usable"] < found[, "own.usable"]), nrow(found), sum(moved > 0.001),
            length(moved), max(moved)))

# --- 4. A change in a loading -------------------------------------------------------
# Harder to see than one in a threshold, so with more persons and in one design.
# ES: Más difícil de ver que uno en un umbral, así que con más personas y en un diseño.
weak <- do.call(rbind, parallel::mclapply(seq_len(repetitions), function(k)
    one_pair(prepared[["3 x 10, 3 traits"]], 1000, 1, 900000 + k, loading = TRUE),
    mc.cores = cores))
m <- 100 * colMeans(weak[, paste0("joint.", columns), drop = FALSE], na.rm = TRUE)
cat(sprintf(paste("\n4. One loading 60%% lower, 3 x 10, 3 traits, 1000 persons, %d pairs: usable %.1f%%,",
                  "false alarms %.1f%%, detected %.1f%%, coverage of means %.1f%% and SDs %.1f%%\n"),
            repetitions, m[1], m[2], m[3], m[4], m[5]))

# With at most one changed block, coverage must agree with 95% and false alarms with at
# most 5%, within three simulation errors. With three, the shortfall is only reported.
# ES: Con un bloque cambiado como mucho, la cobertura debe concordar con el 95 % y las
# falsas alarmas con un 5 % como mucho, a menos de tres errores de simulación. Con tres,
# el desvío solo se informa.
error <- function(x) stats::sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))
large <- cases$n[jobs$case] == 500
few <- cases$changed[jobs$case] <= 1
for (name in c("joint.means", "joint.sds"))
    stopifnot(abs(mean(found[large & few, name], na.rm = TRUE) - 0.95) <
                  3 * error(found[large & few, name]))
alarm <- found[large & few, "joint.false_alarm"]
stopifnot(mean(alarm, na.rm = TRUE) < 0.05 + 3 * max(error(alarm), 0.01),
          mean(found[large, "joint.usable"]) > 0.9,
          mean(found[large & cases$changed[jobs$case] == 1, "joint.detected"], na.rm = TRUE) > 0.8,
          mean(moved > 0.001) < 0.02)
cat("\nEverything agrees\n")
