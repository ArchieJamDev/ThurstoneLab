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
# Estimation of the Thurstonian IRT model.
# ES: Estimación del modelo IRT thurstoniano.
#
# ThurMod writes the model and corrects the fit; lavaan estimates it. The
# module adds what neither covers: starting values with the declared direction,
# standardized loadings, the p value and confidence interval of the corrected
# RMSEA, formats that leave comparisons unknown, and the check that the solution
# can be used. Plain R on plain data.
# ES: ThurMod escribe el modelo y corrige el ajuste; lavaan lo estima. El módulo
# añade lo que ninguno cubre: valores iniciales con la dirección declarada,
# cargas estandarizadas, el valor p y el intervalo de confianza del RMSEA
# corregido, los formatos que dejan comparaciones sin conocer, y la comprobación de que la solución se puede usar. R simple sobre
# datos simples.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_model_input()
#
# What the estimation needs, from the design and the answers. ThurMod wants the
# statements numbered and the numbers sorted within each block: they are
# numbered in the order of the blocks, and only the repeated statements of a
# linked design may need to change places. Only persons with a valid answer in
# every block enter: lavaan would drop the others anyway, without saying so.
# ES: Lo que necesita la estimación, a partir del diseño y las respuestas.
# ThurMod quiere las afirmaciones numeradas y los números ordenados dentro de
# cada bloque: se numeran en el orden de los bloques, y solo las afirmaciones
# repetidas de un diseño enlazado pueden tener que cambiar de lugar. Solo entran
# las personas con una respuesta válida en todos los bloques: lavaan quitaría a
# las demás de todos modos, sin decirlo.
#
# Output: list(statements, trait, direction: one value per statement; traits;
#   blocks: matrix of statement numbers; block_no: their numbers in the panel;
#   pairs: data.frame(block, first, second); y: persons x comparisons; used:
#   rows that enter; partial: whether the format leaves comparisons unknown).
# -----------------------------------------------------------------------------
.tl_model_input <- function(design, answers) {
    named <- design$blocks[design$usable, , drop = FALSE]
    size <- ncol(named)
    names <- unique(as.vector(t(named)))
    at <- match(names, design$statements$statement)
    traits <- design$traits[design$traits %in% design$statements$trait[at]]
    blocks <- matrix(match(named, names), ncol = size)
    combos <- utils::combn(size, 2)
    y <- lapply(seq_len(nrow(blocks)), function(b) {
        place <- order(blocks[b, ])
        i <- place[combos[1, ]]
        j <- place[combos[2, ]]
        column <- match(paste(pmin(i, j), pmax(i, j)), paste(combos[1, ], combos[2, ]))
        found <- answers$y[[b]][, column, drop = FALSE]
        found[, i > j] <- 1 - found[, i > j]
        found
    })
    blocks <- matrix(apply(blocks, 1, sort), ncol = size, byrow = TRUE)
    y <- do.call(cbind, y)
    pairs <- .tl_pair_numbers(blocks)
    colnames(y) <- paste0("i", pairs$first, "i", pairs$second)
    valid <- answers$status == "ordered" | answers$status == "partial"
    list(statements = names, block_no = design$usable, traits = traits,
         trait = match(design$statements$trait[at], traits),
         direction = design$statements$direction[at],
         blocks = blocks, pairs = pairs, y = y,
         used = which(rowSums(!valid) == 0), n_total = nrow(y),
         partial = any(answers$status == "partial"), format = answers$format)
}

# Comparisons of each block, in the order of combn().
# ES: Comparaciones de cada bloque, en el orden de combn().
.tl_pair_numbers <- function(blocks) {
    combos <- utils::combn(ncol(blocks), 2)
    data.frame(block = rep(seq_len(nrow(blocks)), each = ncol(combos)),
               first = as.vector(t(blocks[, combos[1, ], drop = FALSE])),
               second = as.vector(t(blocks[, combos[2, ], drop = FALSE])))
}

# -----------------------------------------------------------------------------
# .tl_limits
#
# Largest sizes that the main analysis estimates. Beyond them it would take hours or
# more memory than an ordinary computer has, so the analysis says so and
# shows everything that does not need the estimation. The measured times are in
# docs/reviews/2026-12-27-priorities-6-7.md.
# ES: Tamaños máximos que estima el análisis principal. Más allá tardaría horas o
# necesitaría más memoria que la de un equipo corriente, así que el análisis lo dice y
# muestra todo lo que no necesita la estimación. Los tiempos medidos están en
# docs/reviews/2026-12-27-priorities-6-7.md.
#
# comparisons - of the design, with complete answers.
# partial - the same when the format leaves comparisons unknown: the estimation is
#   repeated hundreds of times.
# grouped - comparisons of the design multiplied by the number of groups.
# persons - with scores, which are searched for one by one.
# ES: comparisons - del diseño, con respuestas completas. partial - lo mismo si el
#   formato deja comparaciones sin conocer: la estimación se repite cientos de veces.
#   grouped - comparaciones del diseño por número de grupos. persons - con puntuación,
#   que se busca una por una.
# -----------------------------------------------------------------------------
.tl_limits <- list(comparisons = 90, partial = 60, grouped = 300, persons = 20000)

# -----------------------------------------------------------------------------
# .tl_estimation_problem()
#
# Why the model cannot be estimated, as a code with its details, or NULL. These
# conditions are known before the estimation, which would fail or, worse, give
# numbers that mean nothing.
# ES: Por qué no se puede estimar el modelo, como código con sus detalles, o
# NULL. Estas condiciones se conocen antes de la estimación, que fallaría o,
# peor, daría números sin significado.
#
# one_column - each statement has a single column of ranks, so a statement in
#   two blocks has no data of its own in each one.
# ES: one_column - cada afirmación tiene una sola columna de rangos, así que una
#   afirmación en dos bloques no tiene datos propios en cada uno.
# largest - comparisons that can be estimated. The simulation has its own limit.
# ES: largest - comparaciones que se pueden estimar. La simulación tiene su propio
#   tope.
# -----------------------------------------------------------------------------
.tl_estimation_problem <- function(design, input, one_column = TRUE, largest = Inf) {
    unusable <- setdiff(seq_along(design$status), which(design$status == "ok"))
    if (length(unusable) > 0)
        return(list(code = "blocks", items = unusable))
    if (one_column && any(design$statements$times > 1))
        return(list(code = "linked",
                    items = design$statements$statement[design$statements$times > 1]))
    if (ncol(input$y) > largest)
        return(list(code = "too_large", n = ncol(input$y), max = largest))
    pair_name <- colnames(input$y)
    describe <- function(k) paste(input$statements[input$pairs$first[k]],
                                  input$statements[input$pairs$second[k]], sep = " – ")
    if (anyDuplicated(pair_name) > 0)
        return(list(code = "repeated_pair", items = describe(which(duplicated(pair_name)))))
    if (length(input$traits) < 2)
        return(list(code = "one_trait"))
    # Pairs of two traits: the loadings cannot be told apart without fixing some
    # of them (Brown & Maydeu-Olivares, 2011).
    # ES: Pares de dos rasgos: las cargas no se pueden separar sin fijar algunas
    # (Brown y Maydeu-Olivares, 2011).
    if (ncol(input$blocks) == 2 && length(input$traits) == 2)
        return(list(code = "pairs_two_traits"))
    few <- tabulate(input$trait, length(input$traits)) < 2
    if (any(few))
        return(list(code = "few_statements", items = input$traits[few]))
    n <- length(input$statements)
    m <- ncol(input$y)
    n_groups <- max(.tl_block_groups(input$blocks))
    n_free <- n + (if (ncol(input$blocks) == 2) 0 else n - n_groups) + choose(length(input$traits), 2)
    if (n_free > choose(m, 2) - ThurMod::redundancies(input$blocks))
        return(list(code = "too_small"))
    # Blocks that were not administered together leave ties in most rows.
    # ES: Los bloques que no se aplicaron juntos dejan empates en casi todas las
    # filas.
    if (length(input$used) < input$n_total / 2)
        return(list(code = "few_rows", used = length(input$used), total = input$n_total))
    if (length(input$used) < 10)
        return(list(code = "few_persons", used = length(input$used)))
    constant <- which(colMeans(input$y[input$used, , drop = FALSE], na.rm = TRUE) %in% c(0, 1, NaN))
    if (length(constant) > 0)
        return(list(code = "constant", items = describe(constant)))
    NULL
}

# -----------------------------------------------------------------------------
# .tl_model_syntax()
#
# ThurMod's lavaan syntax with two changes.
# 1. Starting values. ThurMod starts every loading as positive, and the
#    estimation can then end in a wrong solution with no warning. The
#    loadings of the reverse-keyed statements start as negative.
# 2. Standardized loadings, S1, S2...: loading / sqrt(loading^2 + unique
#    variance). The raw ones depend on the unique variance fixed in each block
#    and cannot be compared between blocks. lavaan gives their standard error.
# ES: La sintaxis lavaan de ThurMod con dos cambios. 1. Valores iniciales:
#    ThurMod inicia todas las cargas en positivo, y la estimación puede acabar
#    en una solución equivocada y sin aviso; las cargas de las afirmaciones
#    inversas empiezan en negativo. 2. Cargas estandarizadas, S1, S2...: las
#    brutas dependen de la varianza única fijada en cada bloque y no se pueden
#    comparar entre bloques. lavaan da su error estándar.
# -----------------------------------------------------------------------------
.tl_model_syntax <- function(blocks, trait, direction, held = NULL) {
    syntax <- ThurMod::syntax.lavaan(blocks, trait, "irt")
    for (i in which(direction < 0)) {
        syntax <- gsub(sprintf("start(1) * L%d *", i), sprintf("start(-1) * L%d *", i),
                       syntax, fixed = TRUE)
        syntax <- gsub(sprintf("start(-1) * L_%d *", i), sprintf("start(1) * L_%d *", i),
                       syntax, fixed = TRUE)
    }
    # Two statements of one trait in a comparison: ThurMod labels the difference
    # of their loadings L1_L2 and starts it at 0.
    # ES: Dos afirmaciones de un mismo rasgo en una comparación: ThurMod llama
    # L1_L2 a la diferencia de sus cargas y la inicia en 0.
    pairs <- .tl_pair_numbers(blocks)
    for (k in seq_len(nrow(pairs))) {
        pair <- c(pairs$first[k], pairs$second[k])
        label <- sprintf("L%d_L%d *", pair[1], pair[2])
        syntax <- gsub(paste("start(0) *", label), sprintf(
            "start(%d) * %s", as.integer(direction[pair[1]] - direction[pair[2]]), label),
            syntax, fixed = TRUE)
    }
    i <- seq_along(trait)
    loading <- .tl_labels(syntax, i, "L")
    unique <- .tl_labels(syntax, i, "e")
    unique <- ifelse(is.na(unique$label), "+ 1",
                     paste(ifelse(unique$sign < 0, "-", "+"), unique$label))
    standardized <- sprintf("S%d := %s%s / sqrt(%s^2 %s)", i, ifelse(loading$sign < 0, "-", ""),
                            loading$label, loading$label, unique)
    # The unique variance of a comparison is the sum of two that start at 1.
    # Without this value lavaan starts it lower and can stop at a local solution.
    # ES: La varianza única de una comparación es la suma de dos que empiezan en 1.
    # Sin este valor lavaan la empieza más abajo y puede detenerse en una solución
    # local.
    syntax <- gsub("~~ (e[0-9]+e[0-9]+ [*])", "~~ start(2) * \\1", syntax)
    fixed <- which(!is.na(held))
    if (length(fixed) > 0)
        syntax <- paste0(syntax, "\n\n# Unique variances kept above zero:\n", paste(sprintf(
            "%s == %s", .tl_labels(syntax, fixed, "e")$label,
            format(held[fixed] * .tl_labels(syntax, fixed, "e")$sign)), collapse = "\n"))
    syntax <- gsub("\n{3,}", "\n\n", syntax)
    paste0(syntax, "\n\n# Standardized loadings:\n", paste(standardized, collapse = "\n"), "\n")
}

# ThurMod writes the loading of a statement as L3 when it is the first of a
# comparison and as L_3, with the sign changed, when it is the second; the unique
# variances, e3 and e_3, work alike. Some statements only have one of the two. In
# blocks of two the unique variances are fixed at 1 and have no label.
# ES: ThurMod escribe la carga de una afirmación como L3 si es la primera de una
# comparación y como L_3, con el signo cambiado, si es la segunda; las varianzas
# únicas, e3 y e_3, funcionan igual. Algunas afirmaciones solo tienen una de las
# dos. En bloques de dos las varianzas únicas están fijas en 1 y no tienen
# etiqueta.
.tl_labels <- function(syntax, i, letter) {
    has <- function(mark) vapply(i, function(k)
        grepl(sprintf(") * %s%s%d *", letter, mark, k), syntax, fixed = TRUE), logical(1))
    plain <- has("")
    turned <- has("_")
    list(label = ifelse(plain, paste0(letter, i), ifelse(turned, paste0(letter, "_", i), NA)),
         sign = ifelse(plain, 1, -1))
}

# -----------------------------------------------------------------------------
# .tl_start()
#
# Unweighted least-squares solution of the model, with the Gauss-Newton method
# and exact derivatives, from the correlations between the comparisons. It is the
# solution that lavaan looks for with ULSMV, so lavaan starts from it, only has to
# confirm it and gives the standard errors and the fit. It is also the step that
# is repeated for each imputation when a format leaves comparisons unknown.
# ES: Solución del modelo por mínimos cuadrados no ponderados, con el método de
# Gauss-Newton y derivadas exactas, a partir de las correlaciones entre las
# comparaciones. Es la solución que busca lavaan con ULSMV, así que lavaan
# empieza en ella, solo tiene que confirmarla y da los errores estándar y el
# ajuste. También es el paso que se repite en cada imputación cuando un formato
# deja comparaciones sin conocer.
#
# Input: r - correlations between the comparisons; input - .tl_model_input();
#   from - a previous solution to start from; held - unique variances to keep
#   fixed, NA for the others.
#   slopes - whether to add the derivatives of the correlations at the solution.
# ES: slopes - si se añaden las derivadas de las correlaciones en la solución.
# Output: list(loading, unique, correlation, usable), and with `slopes` also
#   `slopes` (one column per loading, free unique variance and correlation) and
#   `free` (the statements of those variances).
# -----------------------------------------------------------------------------
.tl_start <- function(r, input, from = NULL, max_iter = 200, held = NULL, slopes = FALSE) {

    n <- length(input$statements)
    n_traits <- length(input$traits)
    m <- nrow(input$pairs)
    a <- matrix(0, m, n)
    a[cbind(seq_len(m), input$pairs$first)] <- 1
    a[cbind(seq_len(m), input$pairs$second)] <- -1
    kept <- which(!is.na(held))
    free <- setdiff(seq_len(n), c(.tl_fixed_unique(input$blocks), kept))
    upper <- which(upper.tri(diag(n_traits)), arr.ind = TRUE)
    low <- lower.tri(r)
    target <- r[low]

    # Parameters in one vector: loadings, free unique variances, correlations.
    # ES: Parámetros en un vector: cargas, varianzas únicas libres,
    # correlaciones.
    split <- function(x) {
        unique <- rep(1, n)
        unique[kept] <- held[kept]
        unique[free] <- x[n + seq_along(free)]
        correlation <- diag(n_traits)
        correlation[upper] <- x[n + length(free) + seq_len(nrow(upper))]
        correlation[upper[, 2:1, drop = FALSE]] <- correlation[upper]
        list(loading = x[seq_len(n)], unique = unique, correlation = correlation)
    }
    moments <- function(x) {
        p <- split(x)
        slope <- vapply(seq_len(n_traits), function(k)
            as.vector(a %*% (p$loading * (input$trait == k))), numeric(m))
        s <- slope %*% p$correlation %*% t(slope) + a %*% (p$unique * t(a))
        list(s = s, slope = slope, across = slope %*% p$correlation)
    }
    correlations <- function(s) {
        d <- diag(s)
        if (any(d <= 0)) NULL else (s / sqrt(outer(d, d)))[low]
    }
    jacobian <- function(now) {
        d <- diag(now$s)
        scale <- sqrt(outer(d, d))
        rho <- now$s / scale
        one <- function(change) {
            relative <- diag(change) / d
            (change / scale - rho * outer(relative, relative, `+`) / 2)[low]
        }
        both <- function(u, v) {
            o <- outer(u, v)
            one(o + t(o))
        }
        cbind(vapply(seq_len(n), function(i) both(a[, i], now$across[, input$trait[i]]), target),
              vapply(free, function(i) one(tcrossprod(a[, i])), target),
              vapply(seq_len(nrow(upper)), function(k)
                  both(now$slope[, upper[k, 1]], now$slope[, upper[k, 2]]), target))
    }

    x <- if (is.null(from)) c(input$direction * 0.8, rep(1, length(free)), rep(0, nrow(upper)))
        else c(from$loading, from$unique[free], from$correlation[upper])
    now <- moments(x)
    residual <- target - correlations(now$s)
    damping <- 1e-3
    converged <- FALSE
    for (iteration in seq_len(max_iter)) {
        j <- jacobian(now)
        normal <- crossprod(j)
        slope <- crossprod(j, residual)
        improved <- FALSE
        while (damping < 1e8) {
            step <- tryCatch(solve(normal + damping * diag(diag(normal) + 1e-6), slope),
                             error = function(e) NULL)
            if (!is.null(step)) {
                trial <- moments(x + as.vector(step))
                fitted <- correlations(trial$s)
                if (!is.null(fitted) && sum((target - fitted)^2) <= sum(residual^2)) {
                    improved <- TRUE
                    break
                }
            }
            damping <- damping * 5
        }
        if (!improved)
            break
        x <- x + as.vector(step)
        now <- trial
        residual <- target - fitted
        damping <- damping / 5
        if (max(abs(step)) < 1e-6) {
            converged <- TRUE
            break
        }
    }
    p <- split(x)
    admissible <- all(p$unique > 0) &&
        min(eigen(p$correlation, symmetric = TRUE, only.values = TRUE)$values) > 0
    c(p, list(usable = converged && admissible, converged = converged,
              distance = sum(residual^2)),
      if (slopes) list(slopes = jacobian(now), free = free))
}

# -----------------------------------------------------------------------------
# .tl_best_start()
#
# The closest solution from three different places. Real data can have several
# local solutions, and one search may stop at a worse one: HEXACO-60 (Li et al.,
# 2025) has versions with one solution and a version with two. An impossible
# solution that is the closest is also returned: it has to be reported, not
# exchanged for a worse one that looks better.
# ES: La solución más cercana desde tres lugares distintos. Los datos reales pueden
# tener varias soluciones locales, y una sola búsqueda puede detenerse en una
# peor. Una solución imposible que sea la más cercana también se devuelve: hay que
# informar de ella, no cambiarla por otra peor que lo parezca menos.
#
# input$start - solution of all the persons together, when `input` is one of
#   their groups. Small groups have many local solutions, and the one to compare
#   is the one that continues that of all the persons, so it is the only start
#   unless it fails.
# ES: input$start - solución de todas las personas juntas, cuando `input` es uno de
#   sus grupos. Los grupos pequeños tienen muchas soluciones locales, y la que hay
#   que comparar es la que continúa la de todas las personas, así que es el único
#   inicio salvo que falle.
# -----------------------------------------------------------------------------
.tl_best_start <- function(r, input, held = NULL) {
    n_traits <- length(input$traits)
    one <- function(loading, correlation) {
        from <- list(loading = input$direction * loading, unique = rep(1, length(input$trait)),
                     correlation = (1 - correlation) * diag(n_traits) + correlation)
        tryCatch(.tl_start(r, input, from, held = held), error = function(e) NULL)
    }
    if (!is.null(input$start)) {
        near <- tryCatch(.tl_start(r, input, input$start, held = held), error = function(e) NULL)
        if (isTRUE(near$converged))
            return(near)
    }
    found <- list(one(0.8, 0), one(0.4, 0.2), one(1.2, 0.2))
    found <- Filter(function(x) isTRUE(x$converged), found)
    if (length(found) > 0)
        found[[which.min(vapply(found, function(x) x$distance, numeric(1)))]]
}

# Statements whose unique variance is fixed at 1: all in blocks of two, and the
# first one of each linked group otherwise (as ThurMod does).
# ES: Afirmaciones cuya varianza única se fija en 1: todas en bloques de dos y, si
# no, la primera de cada grupo enlazado (como hace ThurMod).
.tl_fixed_unique <- function(blocks) {
    if (ncol(blocks) == 2)
        return(sort(unique(as.vector(blocks))))
    .tl_first_of_group(blocks)
}
.tl_first_of_group <- function(blocks)
    as.vector(tapply(blocks[, 1], .tl_block_groups(blocks), min))

# -----------------------------------------------------------------------------
# .tl_tetrachoric()
#
# Correlations between the comparisons (tetrachoric): the correlation of two
# normal variables that gives the observed proportion of joint preferences, once
# each variable is cut at its own proportion. Newton's method on all the pairs at
# the same time; equal to lavaan::lavCor(), and much faster.
# ES: Correlaciones entre las comparaciones (tetracóricas): la correlación de dos
# variables normales que da la proporción observada de preferencias conjuntas,
# una vez cortada cada variable en su propia proporción. Método de Newton sobre
# todos los pares a la vez; igual a lavaan::lavCor() y mucho más rápido.
# -----------------------------------------------------------------------------
.tl_tetrachoric <- function(y) {
    y <- as.matrix(y)
    n <- nrow(y)
    p <- colMeans(y)
    cut <- stats::qnorm(p)
    index <- which(lower.tri(diag(ncol(y))), arr.ind = TRUE)
    a <- cut[index[, 1]]
    b <- cut[index[, 2]]
    joint <- (crossprod(y) / n)[index]
    # An empty cell would give a correlation of 1 or -1: like lavaan, half a
    # person is added to it.
    # ES: Una celda vacía daría una correlación de 1 o -1: como lavaan, se le
    # añade media persona.
    half <- 0.5 / n
    lowest <- pmax(0, p[index[, 1]] + p[index[, 2]] - 1)
    highest <- pmin(p[index[, 1]], p[index[, 2]])
    joint <- pmin(pmax(joint, lowest + half), highest - half)
    r <- sin(pi / 2 * pmin(pmax((joint - p[index[, 1]] * p[index[, 2]]) * 4, -0.9), 0.9))
    for (iteration in 1:50) {
        density <- exp(-(a^2 - 2 * r * a * b + b^2) / (2 * (1 - r^2))) / (2 * pi * sqrt(1 - r^2))
        change <- (joint - pbivnorm::pbivnorm(a, b, r)) / density
        # Never more than half of the way to 1 or -1.
        # ES: Nunca más de la mitad del camino hacia 1 o -1.
        change <- pmin(pmax(change, (-1 - r) / 2), (1 - r) / 2)
        r <- r + change
        if (max(abs(change)) < 1e-10)
            break
    }
    out <- diag(ncol(y))
    out[index] <- out[index[, 2:1, drop = FALSE]] <- r
    dimnames(out) <- list(colnames(y), colnames(y))
    out
}

# -----------------------------------------------------------------------------
# .tl_start_table()
#
# The solution of .tl_start() as the table of starting values that lavaan reads.
# ES: La solución de .tl_start() como la tabla de valores iniciales que lee
# lavaan.
# -----------------------------------------------------------------------------
.tl_start_table <- function(syntax, y, input, start) {
    m <- nrow(input$pairs)
    slope <- matrix(0, m, length(input$traits))
    for (side in c("first", "second")) {
        i <- input$pairs[[side]]
        at <- cbind(seq_len(m), input$trait[i])
        slope[at] <- slope[at] + (if (side == "first") 1 else -1) * start$loading[i]
    }
    a <- matrix(0, m, length(input$statements))
    a[cbind(seq_len(m), input$pairs$first)] <- 1
    a[cbind(seq_len(m), input$pairs$second)] <- -1
    unique <- a %*% (start$unique * t(a))
    total <- diag(slope %*% start$correlation %*% t(slope) + unique)

    p <- lavaan::parTable(suppressWarnings(.tl_lavaan(syntax, y, "ULSMV", do.fit = FALSE)))
    p <- as.data.frame(p)[c("lhs", "op", "rhs", "start")]
    names(p)[4] <- "est"
    trait_no <- function(x) as.integer(sub("^Trait", "", x))
    pair_no <- function(x) match(x, colnames(y))
    of_trait <- grepl("^Trait[0-9]+$", p$lhs)
    rows <- which(p$op == "=~")
    p$est[rows] <- slope[cbind(pair_no(p$rhs[rows]), trait_no(p$lhs[rows]))]
    rows <- which(p$op == "~~" & of_trait)
    p$est[rows] <- start$correlation[cbind(trait_no(p$lhs[rows]), trait_no(p$rhs[rows]))]
    rows <- which(p$op == "~~" & !of_trait)
    p$est[rows] <- unique[cbind(pair_no(p$lhs[rows]), pair_no(p$rhs[rows]))]
    rows <- which(p$op == "|")
    at <- pair_no(p$lhs[rows])
    p$est[rows] <- -stats::qnorm(colMeans(y))[at] * sqrt(total)[at]
    p[p$op %in% c("=~", "~~", "|"), ]
}

# lavaan 0.7 takes the robust standard errors of ULSMV and WLSMV from the observed
# information; 0.6 used the expected one. The expected one is kept, so that the same
# data give the same errors with any version, and the simulation agrees with them.
# ES: lavaan 0.7 toma los errores estándar robustos de ULSMV y WLSMV de la información
# observada; la 0.6 usaba la esperada. Se mantiene la esperada, para que los mismos
# datos den los mismos errores con cualquier versión y la simulación coincida.
.tl_expected_information <- function()
    if ("information.bread" %in% gsub("_", ".", names(lavaan::lavOptions()), fixed = TRUE))
        list(information.bread = "expected")

.tl_lavaan <- function(syntax, y, estimator, ...)
    do.call(lavaan::lavaan, c(
        list(syntax, data = as.data.frame(y), ordered = TRUE, auto.fix.first = FALSE,
             auto.th = TRUE, parameterization = "theta", estimator = estimator, ...),
        .tl_expected_information()))

# -----------------------------------------------------------------------------
# .tl_fit_model()
#
# Estimates the model and returns plain tables, never the lavaan object: they
# are what jamovi stores between runs.
# ES: Estima el modelo y devuelve tablas simples, nunca el objeto de lavaan: son
# lo que jamovi guarda entre ejecuciones.
#
# Output: list(error) if lavaan stopped; otherwise loadings, thresholds,
#   correlations, residuals, fit, n, n_free, pars and correlation (for
#   .tl_scores()), covariance (of loadings, unique variances, thresholds and
#   correlations, for .tl_group_values()) and problems (see .tl_solution_problems()). A solution that did
#   not converge has only `problems`.
# ES: Salida: list(error) si lavaan se detuvo; si no, las tablas, lo que necesita
#   .tl_scores() y los problemas de la solución. Una solución sin convergencia
#   solo tiene `problems`.
# -----------------------------------------------------------------------------
.tl_fit_model <- function(input, estimator = "ULSMV", level = 0.95,
                          checkpoint = function() NULL) {
    y <- input$y[input$used, , drop = FALSE]
    if (input$partial)
        return(.tl_fit_partial(input, y, estimator, level, checkpoint))
    held <- rep(NA_real_, length(input$statements))
    held[input$held] <- 0.05
    for (round in 1:4) {
        found <- .tl_estimate(input, y, estimator, held = held)
        if (is.null(found$estimates))
            return(found)
        model <- .tl_model_tables(input, y, found$estimates, found$measures, found$residuals,
                                  level, found$messages, held)
        model$covariance <- found$covariance
        more <- .tl_near_zero(model)
        if (length(more) == 0)
            break
        checkpoint()
        held[more] <- 0.05
    }
    model
}

# -----------------------------------------------------------------------------
# .tl_near_zero()
#
# Unique variances below or almost at zero that the model may keep above it. Only
# if nothing else is wrong and their interval holds positive values: then the
# negative estimate can come from sampling error alone (Savalei & Kolenikov,
# 2008). Otherwise the solution stays unusable. The statements that were fixed
# are named in the results.
# ES: Varianzas únicas por debajo de cero, o casi en él, que el modelo puede
# mantener por encima. Solo si no hay ningún otro problema y su intervalo contiene
# valores positivos: entonces la estimación negativa puede deberse solo al error de
# muestreo. Si no, la solución sigue sin poder usarse. Los resultados nombran las
# afirmaciones fijadas.
#
# The rule is the same for all the persons and for each group. A group used to be
# rescued whatever its problems, which could hide a block that works differently or
# a group too small; now its solution is not usable, and the results say why.
# ES: La regla es la misma para todas las personas y para cada grupo. Antes un grupo
# se rescataba fueran cuales fueran sus problemas, lo que podía ocultar un bloque que
# funciona distinto o un grupo demasiado pequeño; ahora su solución no se puede usar,
# y los resultados dicen por qué.
# -----------------------------------------------------------------------------
.tl_near_zero <- function(model) {
    codes <- vapply(model$problems, function(p) p$code, character(1))
    possible <- codes %in% c("negative_variance", "extreme_loading")
    if (length(codes) == 0 || !all(possible))
        return(integer(0))
    l <- model$loadings
    low <- setdiff(which(l$unique <= 0 | (abs(l$std) > 0.99 & l$unique < 0.05)), model$held)
    if (length(low) > 0 && all(is.finite(l$unique_se[low])) &&
        all(l$unique[low] + 1.96 * l$unique_se[low] > 0)) low
    else integer(0)
}

# One estimation with complete comparisons: list(estimates (one row per
# parameter), measures, residuals, covariance), or the error or problem.
# ES: Una estimación con las comparaciones completas: list(estimates (una fila
# por parámetro), measures, residuals, covariance), o el error o problema.
#
# cold - whether to try again from the default start. Imputations do not: they
#   draw another completion, and they need the covariance of the parameters.
# ES: cold - si se intenta de nuevo desde el inicio por defecto. Las imputaciones
#   no lo hacen: sortean otra compleción, y necesitan la covarianza de los
#   parámetros.
.tl_estimate <- function(input, y, estimator, cold = TRUE, held = NULL) {
    syntax <- .tl_model_syntax(input$blocks, input$trait, input$direction, held)
    messages <- character(0)
    run <- function(...) tryCatch(withCallingHandlers(
        .tl_lavaan(syntax, y, estimator, ...),
        warning = function(w) {
            messages <<- c(messages, conditionMessage(w))
            invokeRestart("muffleWarning")
        }), error = function(e) e)
    good <- function(fit) !inherits(fit, "error") && isTRUE(lavaan::lavInspect(fit, "converged"))

    start <- tryCatch(.tl_best_start(.tl_tetrachoric(y), input, held), error = function(e) NULL)
    fit <- NULL
    if (!is.null(start))
        fit <- run(start = .tl_start_table(syntax, y, input, start))
    # Without a usable start, or if lavaan cannot use it, from the signs of the
    # declared directions.
    # ES: Sin un inicio utilizable, o si lavaan no puede usarlo, desde los signos
    # de las direcciones declaradas.
    if (!cold && is.null(fit))
        return(list(problems = list(list(code = "not_converged"))))
    if (is.null(fit) || (cold && !good(fit))) {
        messages <- character(0)
        fit <- run()
    }
    if (inherits(fit, "error"))
        return(list(error = conditionMessage(fit), messages = messages))
    if (!good(fit))
        return(list(problems = list(list(code = "not_converged")), messages = messages))

    e <- as.data.frame(suppressWarnings(lavaan::parameterEstimates(fit)))
    pick <- function(rows) list(est = e$est[rows], se = e$se[rows])
    signed <- function(labels) {
        found <- pick(match(labels$label, e$label))
        list(est = found$est * labels$sign, se = found$se)
    }
    i <- seq_along(input$statements)
    loading <- signed(.tl_labels(syntax, i, "L"))
    unique <- signed(.tl_labels(syntax, i, "e"))
    if (ncol(input$blocks) == 2)
        unique <- list(est = rep(1, length(i)), se = rep(0, length(i)))
    # lavaan may give no error for the ones that are fixed.
    # ES: lavaan puede no dar error para las que están fijas.
    unique$se[c(.tl_fixed_unique(input$blocks), which(!is.na(held)))] <- 0
    standard <- pick(match(paste0("S", i), e$label))
    threshold <- pick(match(paste(colnames(y), "|"), paste(e$lhs, e$op)))
    # The sign of a whole trait is arbitrary: changing it in its loadings, its
    # correlations and its scores gives exactly the same model. Each trait takes
    # the sign that agrees with most of its declared directions.
    # ES: El signo de un rasgo entero es arbitrario: cambiarlo en sus cargas, sus
    # correlaciones y sus puntuaciones da exactamente el mismo modelo. Cada rasgo
    # toma el signo que concuerda con la mayoría de sus direcciones declaradas.
    turn <- .tl_trait_signs(standard$est, input$trait, input$direction)
    pairs <- .tl_trait_pairs(length(input$traits))
    of <- function(k) paste0("Trait", k)
    r <- pick(vapply(seq_len(nrow(pairs)), function(k) {
        a <- of(pairs[k, 1])
        b <- of(pairs[k, 2])
        which(e$op == "~~" & ((e$lhs == a & e$rhs == b) | (e$lhs == b & e$rhs == a)))[1]
    }, integer(1)))
    row <- function(kind, x, sign = 1) data.frame(kind = kind, est = x$est * sign, se = x$se)
    estimates <- rbind(
        row("loading", loading, turn[input$trait]), row("unique", unique),
        row("std", standard, turn[input$trait]), row("threshold", threshold),
        row("r", r, turn[pairs[, 1]] * turn[pairs[, 2]]))

    measures <- lavaan::fitMeasures(fit, c("chisq.scaled", "df.scaled", "baseline.chisq.scaled",
                                           "baseline.df.scaled", "srmr", "npar"))
    observed <- unclass(lavaan::lavInspect(fit, "sampstat")$cov)
    implied <- unclass(lavaan::lavInspect(fit, "implied")$cov)
    order <- match(colnames(y), colnames(observed))
    low <- lower.tri(observed)
    joint <- {
        v <- unclass(lavaan::vcov(fit))
        loading <- .tl_labels(syntax, i, "L")
        unique <- .tl_labels(syntax, i, "e")
        r_name <- function(a, b) paste0(of(a), "~~", of(b))
        at <- match(r_name(pairs[, 1], pairs[, 2]), colnames(v))
        at <- ifelse(is.na(at), match(r_name(pairs[, 2], pairs[, 1]), colnames(v)), at)
        at <- c(match(loading$label, colnames(v)), match(unique$label, colnames(v)),
                match(paste0(colnames(y), "|t1"), colnames(v)), at)
        sign <- c(loading$sign * turn[input$trait], unique$sign, rep(1, ncol(y)),
                  turn[pairs[, 1]] * turn[pairs[, 2]])
        v <- v[at, at] * outer(sign, sign)
        # A fixed unique variance has no parameter, so no uncertainty.
        # ES: Una varianza única fija no tiene parámetro, y por tanto tampoco
        # incertidumbre.
        v[is.na(v)] <- 0
        v
    }
    list(estimates = estimates, measures = as.list(measures), messages = messages,
         covariance = joint,
         residuals = data.frame(
             observed = observed[order, order][low],
             expected = stats::cov2cor(implied[order, order])[low]))
}

# Pairs of traits, one per row, in the order of combn().
# ES: Pares de rasgos, uno por fila, en el orden de combn().
.tl_trait_pairs <- function(n) t(utils::combn(n, 2))

# -----------------------------------------------------------------------------
# .tl_model_tables()
#
# Tables of the module from the estimates. `df` is the degrees of freedom of each
# interval: infinite, except with imputations.
# ES: Tablas del módulo a partir de las estimaciones. `df` son los grados de
# libertad de cada intervalo: infinitos, salvo con imputaciones.
# -----------------------------------------------------------------------------
.tl_model_tables <- function(input, y, estimates, measures, residuals, level, messages = NULL,
                             held = NULL) {
    if (is.null(estimates$df))
        estimates$df <- Inf
    of <- function(kind) estimates[estimates$kind == kind, ]
    margin <- function(x) stats::qt(1 - (1 - level) / 2, x$df) * x$se
    p_value <- function(x) 2 * stats::pt(-abs(x$est / x$se), x$df)
    std <- of("std")
    loadings <- data.frame(
        statement = input$statements,
        block = input$block_no[vapply(seq_along(input$statements), function(i)
            which(rowSums(input$blocks == i) > 0)[1], integer(1))],
        trait = input$traits[input$trait], direction = input$direction,
        loading = of("loading")$est, se = of("loading")$se,
        std = std$est, std_se = std$se, lower = std$est - margin(std), upper = std$est + margin(std),
        p = p_value(std), unique = of("unique")$est, unique_se = of("unique")$se,
        stringsAsFactors = FALSE)
    t <- of("threshold")
    thresholds <- data.frame(
        block = input$block_no[input$pairs$block], first = input$statements[input$pairs$first],
        second = input$statements[input$pairs$second], preferred = unname(colMeans(y, na.rm = TRUE)),
        threshold = t$est, se = t$se, lower = t$est - margin(t), upper = t$est + margin(t),
        stringsAsFactors = FALSE)
    r <- of("r")
    pairs <- .tl_trait_pairs(length(input$traits))
    correlations <- data.frame(
        first = input$traits[pairs[, 1]], second = input$traits[pairs[, 2]], r = r$est, se = r$se,
        lower = r$est - margin(r), upper = r$est + margin(r), p = p_value(r),
        stringsAsFactors = FALSE)
    correlation <- diag(length(input$traits))
    correlation[pairs] <- correlation[pairs[, 2:1, drop = FALSE]] <- r$est

    index <- which(lower.tri(diag(nrow(input$pairs))), arr.ind = TRUE)
    residuals$a <- index[, 1]
    residuals$b <- index[, 2]
    list(messages = messages, loadings = loadings, thresholds = thresholds,
         correlations = correlations, correlation = correlation, residuals = residuals,
         fit = .tl_corrected_fit(measures, input$blocks, length(input$used)),
         n = length(input$used), n_free = measures$npar,
         pars = list(loading = loadings$loading, unique = loadings$unique, trait = input$trait,
                     threshold = thresholds$threshold),
         held = which(!is.na(held)),
         problems = .tl_solution_problems(loadings, correlations, correlation, which(!is.na(held))))
}

# 1 or -1 for each trait: -1 if its loadings add up against the declaration.
# ES: 1 o -1 para cada rasgo: -1 si sus cargas suman en contra de lo declarado.
.tl_trait_signs <- function(std, trait, direction)
    vapply(seq_len(max(trait)), function(k)
        if (isTRUE(sum((std * direction)[trait == k]) < 0)) -1 else 1, numeric(1))

# -----------------------------------------------------------------------------
# .tl_corrected_fit()
#
# Ranking three or more statements makes one comparison follow from the other two in
# some orders, so the model has fewer degrees of freedom than lavaan counts.
# ThurMod::fit.correct() gives the corrected degrees of freedom, RMSEA and CFI;
# the p value and the 90% interval of the RMSEA use the same correction.
# ES: Al ordenar tres o más afirmaciones, una comparación se deduce de las otras dos en
# algunos órdenes, así que el modelo tiene menos grados de libertad de los que
# cuenta lavaan. ThurMod::fit.correct() da los grados de libertad, el RMSEA y el
# CFI corregidos; el valor p y el intervalo del 90 % del RMSEA usan la misma
# corrección.
# -----------------------------------------------------------------------------
.tl_corrected_fit <- function(m, blocks, n) {
    corrected <- suppressWarnings(ThurMod::fit.correct(
        n, blocks, m$chisq.scaled, m$df.scaled, m$baseline.chisq.scaled, m$baseline.df.scaled))
    df <- corrected[[1]]
    out <- data.frame(chisq = m$chisq.scaled, df = df, p = NA_real_, cfi = NA_real_,
                      rmsea = NA_real_, lower = NA_real_, upper = NA_real_, srmr = m$srmr)
    if (!is.finite(m$chisq.scaled) || df < 1)
        return(out)
    interval <- .tl_rmsea_interval(m$chisq.scaled, df, n)
    out$p <- stats::pchisq(m$chisq.scaled, df, lower.tail = FALSE)
    out$cfi <- corrected[[3]]
    out$rmsea <- corrected[[2]]
    out$lower <- interval[1]
    out$upper <- interval[2]
    out
}

# Interval of the RMSEA from the noncentral chi-square distribution.
# ES: Intervalo del RMSEA a partir de la distribución chi cuadrado no central.
.tl_rmsea_interval <- function(chisq, df, n, level = 0.90) {
    bound <- function(probability) {
        excess <- function(ncp) stats::pchisq(chisq, df, ncp) - probability
        if (excess(0) <= 0)
            return(0)
        high <- max(chisq, 1)
        while (excess(high) > 0)
            high <- 2 * high
        sqrt(stats::uniroot(excess, c(0, high), tol = 1e-8)$root / (df * (n - 1)))
    }
    c(bound(1 - (1 - level) / 2), bound((1 - level) / 2))
}

# -----------------------------------------------------------------------------
# .tl_solution_problems()
#
# Signs that a converged solution cannot be used. A good fit does not rule them
# out: with all statements positive, a model with CFI = .998 gave correlations
# near -1 between traits simulated without correlation. Each problem is a list
# with its code and the items it concerns; any of them withholds the scores.
# ES: Señales de que una solución convergida no se puede usar. Un buen ajuste no
# las descarta: con todas las afirmaciones positivas, un modelo con CFI = 0,998
# dio correlaciones cercanas a -1 entre rasgos simulados sin correlación. Cada
# problema es una lista con su código y los elementos afectados; con cualquiera
# de ellos no se dan puntuaciones.
# -----------------------------------------------------------------------------
.tl_solution_problems <- function(loadings, correlations, correlation, held = integer(0)) {

    problems <- list()
    add <- function(code, items) if (length(items) > 0)
        problems[[length(problems) + 1]] <<- list(code = code, items = items)

    add("no_se", loadings$statement[!is.finite(loadings$se) | !is.finite(loadings$std_se)])
    add("negative_variance", loadings$statement[!is.finite(loadings$unique) | loadings$unique <= 0])
    add("extreme_loading", loadings$statement[setdiff(which(abs(loadings$std) > 0.99), held)])

    # A smallest eigenvalue near zero: some trait is a combination of the others
    # (for two traits, 0.02 is a correlation of .98).
    # ES: Un autovalor mínimo cercano a cero: algún rasgo es una combinación de
    # los demás (con dos rasgos, 0,02 es una correlación de 0,98).
    values <- eigen(correlation, symmetric = TRUE, only.values = TRUE)$values
    if (min(values) < 0.02) {
        worst <- which(abs(correlations$r) >= max(0.9 * max(abs(correlations$r)), 0))
        add("correlations", sprintf("%s – %s (%.2f)", correlations$first[worst],
                                    correlations$second[worst], correlations$r[worst]))
    }

    # A trait none of whose loadings can be told apart from zero: the search
    # stopped at one of many solutions that fit almost the same.
    # ES: Un rasgo sin ninguna carga distinguible de cero: la búsqueda se detuvo en
    # una de muchas soluciones que ajustan casi igual.
    zero <- is.na(loadings$lower) | (loadings$lower <= 0 & loadings$upper >= 0)
    if (length(problems) == 0)
        add("undetermined", names(which(tapply(zero, factor(
            loadings$trait, levels = unique(loadings$trait)), all))))

    # Contrary to the declared direction beyond sampling error.
    # ES: Contraria a la dirección declarada más allá del error de muestreo.
    against <- loadings$direction * loadings$std
    clear <- ifelse(loadings$direction > 0, loadings$upper < 0, loadings$lower > 0)
    contrary <- which(against < 0 & clear)
    add("contrary", loadings$statement[contrary])
    problems
}

# -----------------------------------------------------------------------------
# .tl_strongest_correlation()
#
# Row of the strongest correlation among those whose interval leaves zero out;
# integer(0) when there is none, because the largest of several correlations that
# could be zero is not a finding.
# ES: Fila de la correlación más fuerte entre las que tienen un intervalo que
# excluye el cero; integer(0) cuando no hay ninguna, porque la mayor de varias
# correlaciones que podrían ser cero no es un hallazgo.
# -----------------------------------------------------------------------------
.tl_strongest_correlation <- function(correlations) {
    clear <- which(correlations$lower > 0 | correlations$upper < 0)
    clear[which.max(abs(correlations$r[clear]))]
}

# -----------------------------------------------------------------------------
# .tl_loading_flags()
#
# Statements to review, one code each or "": "contrary" (sign against the
# declared direction), "imprecise" (the interval includes zero) or "low" (below
# .30, an orientative value).
# ES: Afirmaciones que conviene revisar, un código cada una o "": signo contrario
# al declarado, intervalo que incluye el cero o carga menor que 0,30 (valor
# orientativo).
# -----------------------------------------------------------------------------
.tl_loading_flags <- function(loadings) {
    ifelse(loadings$direction * loadings$std < 0, "contrary",
        ifelse(is.na(loadings$lower) | (loadings$lower <= 0 & loadings$upper >= 0), "imprecise",
            ifelse(abs(loadings$std) < 0.30, "low", "")))
}

# -----------------------------------------------------------------------------
# .tl_estimation_code()
#
# R code that continues .tl_design_code() and repeats the estimation. It is run
# by validation/estimation_equivalence.R.
# ES: Código R que continúa el de .tl_design_code() y repite la estimación. Lo
# ejecuta validation/estimation_equivalence.R.
#
# format, columns - see R/response-helpers.R; columns is NULL when each
#   statement is its own column.
# held - statements whose unique variance was kept at 0.05 (.tl_near_zero()).
# ES: held - afirmaciones cuya varianza única se mantuvo en 0,05.
# models - other models estimated (.tl_fit_other()), by name.
# ES: models - otros modelos estimados, por nombre.
# group - name of the variable of groups and number of groups, or NULL.
# ES: group - nombre de la variable de grupos y número de grupos, o NULL.
# -----------------------------------------------------------------------------
.tl_estimation_code <- function(estimator, highest_preferred = FALSE, format = "ranks",
                                columns = NULL, models = list(), held = integer(0),
                                group = NULL) {
    paste(c("library(lavaan)",
       "",
       .tl_code_answers(format, highest_preferred, columns),
       "turned <- first > second  # ThurMod wants the lower number first",
       "y[, turned] <- 1 - y[, turned]",
       "y <- as.data.frame(y)",
       "names(y) <- paste0(\"i\", pmin(first, second), \"i\", pmax(first, second))",
       "",
       "# Starting values with the declared direction",
       "syntax <- syntax.lavaan(blocks, itf, \"irt\")",
       "for (i in which(direction < 0)) {",
       "    syntax <- gsub(sprintf(\"start(1) * L%d *\", i),",
       "                   sprintf(\"start(-1) * L%d *\", i), syntax, fixed = TRUE)",
       "    syntax <- gsub(sprintf(\"start(-1) * L_%d *\", i),",
       "                   sprintf(\"start(1) * L_%d *\", i), syntax, fixed = TRUE)",
       "}",
       "pairs <- pair.combn(blocks)",
       "for (k in seq_len(nrow(pairs))) {  # two statements of one trait",
       "    label <- sprintf(\"L%d_L%d *\", pairs[k, 1], pairs[k, 2])",
       "    start <- direction[pairs[k, 1]] - direction[pairs[k, 2]]",
       "    syntax <- gsub(paste(\"start(0) *\", label),",
       "                   sprintf(\"start(%d) * %s\", start, label), syntax, fixed = TRUE)",
       "}",
       "# The unique variance of a comparison is the sum of two that start at 1",
       "syntax <- gsub(\"~~ (e[0-9]+e[0-9]+ [*])\", \"~~ start(2) * \\\\1\", syntax)",
       if (length(held) > 0) c(
           "# Unique variances kept above zero",
           sprintf("for (i in c(%s)) {", paste(held, collapse = ", ")),
           "    turned <- grepl(sprintf(\"* e_%d *\", i), syntax, fixed = TRUE)",
           "    syntax <- paste0(syntax, sprintf(if (turned) \"\\ne_%d == -0.05\" else",
           "        \"\\ne%d == 0.05\", i))",
           "}"),
       "",
       "fit <- lavaan(syntax, data = y, ordered = TRUE, auto.fix.first = FALSE,",
       "              auto.th = TRUE, parameterization = \"theta\",",
       sprintf("              estimator = \"%s\"%s)", estimator,
               if (is.null(.tl_expected_information())) "" else
                   ", information.bread = \"expected\""),
       "parameterEstimates(fit)",
       "m <- fitMeasures(fit)",
       "fit.correct(nrow(y), blocks, m[\"chisq.scaled\"], m[\"df.scaled\"],",
       "            m[\"baseline.chisq.scaled\"], m[\"baseline.df.scaled\"])",
       if (length(models) > 0) .tl_code_models(models, estimator),
       if (!is.null(group)) .tl_code_groups(group, estimator)), collapse = "\n")
}

# The answers as paired comparisons (y), and the statements of each one.
# ES: Las respuestas como comparaciones por pares (y), y las afirmaciones de cada una.
.tl_code_answers <- function(format, highest_preferred, columns) {
    # The limits of the format, with the block size as the code writes it.
    # ES: Los límites del formato, con el tamaño de bloque como lo escribe el código.
    range <- .tl_format_range(format, "ncol(blocks)")
    # Texts become NA here, as impossible values do: both leave the person out.
    # ES: Los textos pasan a NA aquí, igual que los valores imposibles: ambos
    # dejan fuera a la persona.
    numbers <- function(which) c(
        sprintf("x <- do.call(cbind, lapply(data[%s], function(v)", which),
        "    suppressWarnings(as.numeric(as.character(v)))))",
        sprintf("x[!x %%in%% %s:%s] <- NA  # values that the format does not have",
                range[1], range[2]))
    read <- switch(format,
        ranks = c(if (highest_preferred) "x <- -x  # the highest number is the most preferred",
                  "ranks <- lapply(split_blocks, function(k) x[, k])"),
        places = c("ranks <- lapply(split_blocks, function(k)",
                   "    t(apply(x[, k], 1, function(v) match(seq_along(v), v))))"),
        best_worst = c("ranks <- lapply(split_blocks, function(k) t(apply(x[, k], 1, function(v) {",
                       "    rank <- c(2, 2, 2)",
                       "    rank[match(v[1], 1:3)] <- 1  # most preferred",
                       "    rank[match(v[2], 1:3)] <- 3  # least preferred",
                       "    rank",
                       "})))"),
        best = c("ranks <- lapply(split_blocks, function(k)",
                 "    cbind(match(x[, k], 1:2), match(x[, k], 2:1)))"),
        pairs = NULL)
    data <- if (is.null(columns)) c(
        "# data: one column per statement with its rank within the block",
        numbers("as.vector(t(block_names))"))
    else c(
        "# data: the columns of the answers, block after block",
        paste(strwrap(paste0("columns <- c(", paste(vapply(columns, encodeString, character(1),
                                                           quote = "\""), collapse = ", "), ")"),
                      width = 62, exdent = 4), collapse = "\n"),
        numbers("columns"))
    compare <- if (format == "pairs") c(
        "y <- 1 * (x == 1)  # 1 = the first statement was preferred",
        "strict <- apply(y, 1, function(row) all(vapply(split(row, rep(seq_len(nrow(blocks)),",
        "    each = ncol(combos))), function(v) !anyNA(v) && !anyDuplicated(vapply(",
        "    seq_len(ncol(blocks)), function(k) sum(v[combos[1, ] == k]) +",
        "        sum(1 - v[combos[2, ] == k]), 0)), NA)))",
        "y <- y[strict, ]",
        "first <- as.vector(t(given[, combos[1, ]]))",
        "second <- as.vector(t(given[, combos[2, ]]))")
    else c(
        "split_blocks <- split(seq_len(ncol(x)), rep(seq_len(nrow(blocks)),",
        "                                             each = ncol(x) / nrow(blocks)))",
        read,
        "strict <- Reduce(`&`, lapply(ranks, function(r) apply(r, 1, function(v)",
        "    !anyNA(v) && !anyDuplicated(v))))",
        "y <- do.call(cbind, lapply(ranks, function(r)",
        "    1 * (r[strict, combos[1, ]] < r[strict, combos[2, ]])))",
        "first <- as.vector(t(given[, combos[1, ]]))",
        "second <- as.vector(t(given[, combos[2, ]]))")
    c(data, "given <- matrix(match(block_names, statements), nrow(blocks))",
      "combos <- combn(ncol(blocks), 2)", compare)
}

.tl_code_models <- function(models, estimator) c("",
    "# Other models",
    unlist(lapply(names(models), function(name) {
        fixed <- models[[name]]$fixed
        if (length(fixed) == 0)
            return(sprintf(
                "fit_%s <- fit.lavaan(blocks, itf, \"%s\", data = y, estimator = \"%s\")",
                name, name, estimator))
        c("# ThurMod fixes one variance, but each linked group of blocks needs one",
          sprintf("fixed <- c(%s)", paste(fixed, collapse = ", ")),
          sprintf("syntax_%s <- paste(c(syntax.lavaan(blocks, itf, \"%s\"),", name, name),
          "    sprintf(\"t%d ~~ 1*t%d\", fixed, fixed)), collapse = \"\\n\")",
          sprintf("fit_%s <- lavaan(syntax_%s, data = y, ordered = TRUE,", name, name),
          "    auto.fix.first = FALSE, auto.var = TRUE, int.lv.free = TRUE,",
          sprintf("    parameterization = \"theta\", estimator = \"%s\")", estimator))
    })))

# All the groups at once.
# ES: Todos los grupos a la vez.
.tl_code_groups <- function(group, estimator) c("",
    "# All the groups at once, with every statement equal and other means and",
    "# standard deviations of the traits. ThurstoneLab compares the groups with",
    "# its own code, from the model of each one",
    sprintf("group <- as.factor(data[[%s]])", encodeString(group$name, quote = "\"")),
    "syntax_groups <- syntax",
    "for (k in unique(itf))",
    "    syntax_groups <- sub(sprintf(\"Trait%d ~~ 1 * Trait%d\", k, k), sprintf(",
    sprintf("        \"Trait%%d ~~ c(1%1$s) * Trait%%d\\nTrait%%d ~ c(0%1$s) * 1\", k, k, k),",
            strrep(", NA", group$n - 1)),
    "        syntax_groups, fixed = TRUE)",
    "fit_groups <- lavaan(syntax_groups, data = data.frame(y, group = group[strict]),",
    "    group = \"group\", group.label = levels(group),",
    "    group.equal = c(\"thresholds\", \"intercepts\"),",
    "    ordered = names(y), auto.fix.first = FALSE, auto.th = TRUE,",
    sprintf("    parameterization = \"theta\", estimator = \"%s\")", estimator))
