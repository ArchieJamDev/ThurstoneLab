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
# RMSEA, and the check that the solution can be used. Plain R on plain data.
# ES: ThurMod escribe el modelo y corrige el ajuste; lavaan lo estima. El módulo
# añade lo que ninguno cubre: valores iniciales con la dirección declarada,
# cargas estandarizadas, el valor p y el intervalo de confianza del RMSEA
# corregido, y la comprobación de que la solución se puede usar. R simple sobre
# datos simples.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_model_input()
#
# What the estimation needs, from the design and the data. The statements are
# numbered in the order of the blocks (1-3 the first block, 4-6 the second...),
# so ThurMod's names of the comparisons (i1i2, i1i3, i2i3...) need no sorting.
# Only persons with a strict order in every block enter: lavaan would drop the
# others anyway, without saying so.
# ES: Lo que necesita la estimación, a partir del diseño y los datos. Las
# afirmaciones se numeran en el orden de los bloques (1-3 el primero, 4-6 el
# segundo...), así que los nombres de las comparaciones de ThurMod no necesitan
# ordenarse. Solo entran las personas con un orden estricto en todos los
# bloques: lavaan quitaría a las demás de todos modos, sin decirlo.
#
# highest_preferred - the highest number marks the most preferred statement. It
#   has to be declared: the other way round the model fits exactly the same, and
#   every score comes out with the sign changed.
# ES: highest_preferred - el número más alto marca la afirmación preferida. Hay
#   que declararlo: al revés, el modelo ajusta exactamente igual y todas las
#   puntuaciones salen con el signo cambiado.
# -----------------------------------------------------------------------------
.tl_model_input <- function(design, data, highest_preferred = FALSE) {
    blocks <- design$blocks[design$usable, , drop = FALSE]
    names <- as.vector(t(blocks))
    at <- match(names, design$statements$statement)
    traits <- design$traits[design$traits %in% design$statements$trait[at]]
    ranks <- .tl_read_ranks(data, names)
    if (highest_preferred)
        ranks <- -ranks
    strict <- rep(TRUE, nrow(ranks))
    for (b in seq_len(nrow(blocks))) {
        x <- ranks[, 3 * (b - 1) + 1:3, drop = FALSE]
        ok <- x[, 1] != x[, 2] & x[, 1] != x[, 3] & x[, 2] != x[, 3]
        strict <- strict & !is.na(ok) & ok
    }
    list(statements = names, block_no = rep(design$usable, each = 3), traits = traits,
         trait = match(design$statements$trait[at], traits),
         direction = design$statements$direction[at],
         blocks = matrix(seq_along(names), ncol = 3, byrow = TRUE),
         ranks = ranks, used = which(strict), n_total = nrow(ranks))
}

# -----------------------------------------------------------------------------
# .tl_comparisons()
#
# Ranks turned into ThurMod's comparisons: ixiy = 1 when statement x is
# preferred to y, which is a lower rank.
# ES: Rangos convertidos en las comparaciones de ThurMod: ixiy = 1 cuando se
# prefiere la afirmación x a la y, es decir, un rango menor.
# -----------------------------------------------------------------------------
.tl_comparisons <- function(ranks) {
    n_blocks <- ncol(ranks) / 3
    first <- rep(3 * (seq_len(n_blocks) - 1), each = 3) + c(1, 1, 2)
    second <- rep(3 * (seq_len(n_blocks) - 1), each = 3) + c(2, 3, 3)
    out <- as.data.frame((ranks[, first, drop = FALSE] < ranks[, second, drop = FALSE]) * 1L)
    names(out) <- paste0("i", first, "i", second)
    out
}

# -----------------------------------------------------------------------------
# .tl_estimation_problem()
#
# Why the model cannot be estimated, as a code with its details, or NULL. These
# conditions are known before the estimation, which would fail or, worse, give
# numbers that mean nothing.
# ES: Por qué no se puede estimar el modelo, como código con sus detalles, o
# NULL. Estas condiciones se conocen antes de la estimación, que fallaría o,
# peor, daría números sin significado.
# -----------------------------------------------------------------------------
.tl_estimation_problem <- function(design, input) {
    unusable <- setdiff(seq_along(design$status), which(design$status == "ok"))
    if (length(unusable) > 0)
        return(list(code = "blocks", items = unusable))
    if (any(design$statements$times > 1))
        return(list(code = "linked",
                    items = design$statements$statement[design$statements$times > 1]))
    if (length(input$traits) < 2)
        return(list(code = "one_trait"))
    few <- tabulate(input$trait, length(input$traits)) < 2
    if (any(few))
        return(list(code = "few_statements", items = input$traits[few]))
    # Blocks that were not administered together leave ties in most rows.
    # ES: Los bloques que no se aplicaron juntos dejan empates en casi todas las
    # filas.
    if (length(input$used) < input$n_total / 2)
        return(list(code = "few_rows", used = length(input$used), total = input$n_total))
    if (length(input$used) < 10)
        return(list(code = "few_persons", used = length(input$used)))
    y <- .tl_comparisons(input$ranks[input$used, , drop = FALSE])
    constant <- which(colMeans(y) %in% c(0, 1))
    if (length(constant) > 0) {
        pairs <- cbind(rep(3 * (seq_len(nrow(input$blocks)) - 1), each = 3) + c(1, 1, 2),
                       rep(3 * (seq_len(nrow(input$blocks)) - 1), each = 3) + c(2, 3, 3))
        return(list(code = "constant", items = paste(
            input$statements[pairs[constant, 1]], input$statements[pairs[constant, 2]],
            sep = " – ")))
    }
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
.tl_model_syntax <- function(blocks, trait, direction) {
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
    for (b in seq_len(nrow(blocks))) for (k in 1:3) {
        pair <- blocks[b, list(1:2, c(1, 3), 2:3)[[k]]]
        label <- sprintf("L%d_L%d *", pair[1], pair[2])
        syntax <- gsub(paste("start(0) *", label), sprintf(
            "start(%d) * %s", as.integer(direction[pair[1]] - direction[pair[2]]), label),
            syntax, fixed = TRUE)
    }
    i <- as.vector(t(blocks))
    loading <- .tl_loading_labels(syntax, i)
    unique <- ifelse(rep(1:3, nrow(blocks)) == 2, paste0("- e_", i), paste0("+ e", i))
    standardized <- sprintf("S%d := %s%s / sqrt(%s^2 %s)", i, ifelse(loading$sign < 0, "-", ""),
                            loading$label, loading$label, unique)
    syntax <- gsub("\n{3,}", "\n\n", syntax)
    paste0(syntax, "\n\n# Standardized loadings:\n", paste(standardized, collapse = "\n"), "\n")
}

# ThurMod writes the loading of a statement as L3 when it is the first of a
# comparison and as L_3, with the sign changed, when it is the second. Some
# statements only have one of the two.
# ES: ThurMod escribe la carga de una afirmación como L3 si es la primera de una
# comparación y como L_3, con el signo cambiado, si es la segunda. Algunas
# afirmaciones solo tienen una de las dos.
.tl_loading_labels <- function(syntax, i) {
    plain <- vapply(i, function(k) grepl(sprintf("* L%d *", k), syntax, fixed = TRUE), logical(1))
    list(label = paste0(ifelse(plain, "L", "L_"), i), sign = ifelse(plain, 1, -1))
}

# -----------------------------------------------------------------------------
# .tl_fit_model()
#
# Estimates the model and returns plain tables, never the lavaan object: they
# are what jamovi stores between runs.
# ES: Estima el modelo y devuelve tablas simples, nunca el objeto de lavaan: son
# lo que jamovi guarda entre ejecuciones.
#
# Output: list(error) if lavaan stopped; otherwise loadings, thresholds,
#   correlations, fit, n, n_free, pars and correlation (for .tl_scores()), and
#   problems (see .tl_solution_problems()). A solution that did not converge has
#   only `problems`.
# ES: Salida: list(error) si lavaan se detuvo; si no, las tablas, lo que necesita
#   .tl_scores() y los problemas de la solución. Una solución sin convergencia
#   solo tiene `problems`.
# -----------------------------------------------------------------------------
.tl_fit_model <- function(input, estimator = "ULSMV", level = 0.95) {

    y <- .tl_comparisons(input$ranks[input$used, , drop = FALSE])
    syntax <- .tl_model_syntax(input$blocks, input$trait, input$direction)
    messages <- character(0)
    fit <- tryCatch(withCallingHandlers(
        lavaan::lavaan(syntax, data = y, ordered = TRUE, auto.fix.first = FALSE, auto.th = TRUE,
                       parameterization = "theta", estimator = estimator),
        warning = function(w) {
            messages <<- c(messages, conditionMessage(w))
            invokeRestart("muffleWarning")
        }), error = function(e) e)
    if (inherits(fit, "error"))
        return(list(error = conditionMessage(fit), messages = messages))
    if (!isTRUE(lavaan::lavInspect(fit, "converged")))
        return(list(problems = list(list(code = "not_converged")), messages = messages))

    e <- as.data.frame(suppressWarnings(lavaan::parameterEstimates(fit, level = level)))
    by_label <- function(labels) e[match(labels, e$label), ]
    n <- length(input$statements)
    i <- seq_len(n)
    position <- rep(1:3, length.out = n)

    label <- .tl_loading_labels(syntax, i)
    raw <- by_label(label$label)
    unique <- by_label(ifelse(position == 2, paste0("e_", i), paste0("e", i)))$est *
        ifelse(position == 2, -1, 1)
    std <- by_label(paste0("S", i))
    loadings <- data.frame(
        statement = input$statements, block = input$block_no, trait = input$traits[input$trait],
        direction = input$direction, loading = raw$est * label$sign, se = raw$se,
        std = std$est, std_se = std$se, lower = std$ci.lower, upper = std$ci.upper,
        p = std$pvalue, unique = unique, stringsAsFactors = FALSE)

    pairs <- data.frame(first = rep(3 * (seq_len(n / 3) - 1), each = 3) + c(1, 1, 2),
                        second = rep(3 * (seq_len(n / 3) - 1), each = 3) + c(2, 3, 3))
    t <- e[e$op == "|", ]
    t <- t[match(paste0("i", pairs$first, "i", pairs$second), t$lhs), ]
    thresholds <- data.frame(
        block = input$block_no[pairs$first], first = input$statements[pairs$first],
        second = input$statements[pairs$second], preferred = unname(colMeans(y)),
        threshold = t$est, se = t$se, lower = t$ci.lower, upper = t$ci.upper,
        stringsAsFactors = FALSE)

    r <- e[e$op == "~~" & grepl("^Trait[0-9]+$", e$lhs) & e$lhs != e$rhs, ]
    a <- as.integer(sub("Trait", "", r$lhs))
    b <- as.integer(sub("Trait", "", r$rhs))
    # The sign of a whole trait is arbitrary: changing it in its loadings, its
    # correlations and its scores gives exactly the same model. Each trait takes
    # the sign that agrees with most of its declared directions.
    # ES: El signo de un rasgo entero es arbitrario: cambiarlo en sus cargas, sus
    # correlaciones y sus puntuaciones da exactamente el mismo modelo. Cada rasgo
    # toma el signo que concuerda con la mayoría de sus direcciones declaradas.
    turn <- .tl_trait_signs(loadings$std, input$trait, input$direction)
    loadings <- .tl_change_sign(loadings, turn[input$trait], c("loading", "std"))
    correlation <- diag(length(input$traits))
    correlations <- data.frame(
        first = input$traits[a], second = input$traits[b], r = r$est, se = r$se,
        lower = r$ci.lower, upper = r$ci.upper, p = r$pvalue, stringsAsFactors = FALSE)
    correlations <- .tl_change_sign(correlations, turn[a] * turn[b], "r")
    correlation[cbind(a, b)] <- correlation[cbind(b, a)] <- correlations$r

    measures <- lavaan::fitMeasures(fit, c("chisq.scaled", "df.scaled", "baseline.chisq.scaled",
                                           "baseline.df.scaled", "srmr", "npar"))
    list(messages = messages, loadings = loadings, thresholds = thresholds,
         correlations = correlations, correlation = correlation,
         fit = .tl_corrected_fit(as.list(measures), input$blocks, length(input$used)),
         n = length(input$used),
         n_free = measures[["npar"]],
         pars = list(loading = loadings$loading, unique = unique, trait = input$trait,
                     threshold = thresholds$threshold),
         problems = .tl_solution_problems(loadings, correlations, correlation))
}

# 1 or -1 for each trait: -1 if its loadings add up against the declaration.
# ES: 1 o -1 para cada rasgo: -1 si sus cargas suman en contra de lo declarado.
.tl_trait_signs <- function(std, trait, direction)
    vapply(seq_len(max(trait)), function(k)
        if (isTRUE(sum((std * direction)[trait == k]) < 0)) -1 else 1, numeric(1))

# Changes the sign of the estimates in `columns` and turns their interval round.
# ES: Cambia el signo de las estimaciones de `columns` y da la vuelta a su
# intervalo.
.tl_change_sign <- function(table, sign, columns) {
    table[columns] <- table[columns] * sign
    limits <- table[c("lower", "upper")] * sign
    table$lower <- pmin(limits$lower, limits$upper)
    table$upper <- pmax(limits$lower, limits$upper)
    table
}

# -----------------------------------------------------------------------------
# .tl_corrected_fit()
#
# Ranking three statements makes one comparison follow from the other two in
# some orders, so the model has fewer degrees of freedom than lavaan counts.
# ThurMod::fit.correct() gives the corrected degrees of freedom, RMSEA and CFI;
# the p value and the 90% interval of the RMSEA use the same correction.
# ES: Al ordenar tres afirmaciones, una comparación se deduce de las otras dos en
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
.tl_solution_problems <- function(loadings, correlations, correlation) {

    problems <- list()
    add <- function(code, items) if (length(items) > 0)
        problems[[length(problems) + 1]] <<- list(code = code, items = items)

    add("no_se", loadings$statement[!is.finite(loadings$se) | !is.finite(loadings$std_se)])
    add("negative_variance", loadings$statement[!is.finite(loadings$unique) | loadings$unique <= 0])
    add("extreme_loading", loadings$statement[which(abs(loadings$std) > 0.99)])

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
# -----------------------------------------------------------------------------
.tl_estimation_code <- function(estimator, highest_preferred = FALSE) {
    paste(c(
        "library(lavaan)",
        "",
        "# data: one column per statement with its rank within the block",
        "ranks <- as.matrix(data[statements])",
        if (highest_preferred) "ranks <- -ranks  # the highest number is the most preferred",
        "strict <- apply(blocks, 1, function(b) apply(ranks[, b], 1, function(x)",
        "    !anyNA(x) && !anyDuplicated(x)))",
        "ranks <- ranks[rowSums(strict) == nrow(blocks), ]",
        "pairs <- pair.combn(blocks)",
        "y <- as.data.frame(1 * (ranks[, pairs[, 1]] < ranks[, pairs[, 2]]))",
        "names(y) <- paste0(\"i\", pairs[, 1], \"i\", pairs[, 2])",
        "",
        "# Starting values with the declared direction",
        "syntax <- syntax.lavaan(blocks, itf, \"irt\")",
        "for (i in which(direction < 0)) {",
        "    syntax <- gsub(sprintf(\"start(1) * L%d *\", i),",
        "                   sprintf(\"start(-1) * L%d *\", i), syntax, fixed = TRUE)",
        "    syntax <- gsub(sprintf(\"start(-1) * L_%d *\", i),",
        "                   sprintf(\"start(1) * L_%d *\", i), syntax, fixed = TRUE)",
        "}",
        "for (k in seq_len(nrow(pairs))) {  # two statements of one trait",
        "    label <- sprintf(\"L%d_L%d *\", pairs[k, 1], pairs[k, 2])",
        "    start <- direction[pairs[k, 1]] - direction[pairs[k, 2]]",
        "    syntax <- gsub(paste(\"start(0) *\", label),",
        "                   sprintf(\"start(%d) * %s\", start, label), syntax, fixed = TRUE)",
        "}",
        "",
        "fit <- lavaan(syntax, data = y, ordered = TRUE, auto.fix.first = FALSE,",
        "              auto.th = TRUE, parameterization = \"theta\",",
        sprintf("              estimator = \"%s\")", estimator),
        "parameterEstimates(fit)",
        "m <- fitMeasures(fit)",
        "fit.correct(nrow(y), blocks, m[\"chisq.scaled\"], m[\"df.scaled\"],",
        "            m[\"baseline.chisq.scaled\"], m[\"baseline.df.scaled\"])"), collapse = "\n")
}
