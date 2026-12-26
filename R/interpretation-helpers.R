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
# Applied interpretations, one per section, and the suggested decision.
# ES: Interpretaciones aplicadas, una por sección, y la decisión sugerida.
#
# Each .tl_say_*() turns results already computed into a named list of sentences
# (result, meaning, error, sample, todo); .tl_labeled() writes it as a list with
# those labels. Nothing is estimated here. A part that does not change the
# reading of these results is left out. `self` only gives the language.
# ES: Cada .tl_say_*() convierte resultados ya calculados en una lista con nombres
# de oraciones (result, meaning, error, sample, todo); .tl_labeled() la escribe
# como lista con esas etiquetas. Aquí no se estima nada. Se omite la parte que no
# cambia la lectura de estos resultados. `self` solo da el idioma.
# -----------------------------------------------------------------------------

# "2", "2 and 6", "2, 6 and 8".
# ES: "2", "2 y 6", "2, 6 y 8".
.tl_join <- function(self, x) {
    n <- length(x)
    if (n < 2)
        return(as.character(x))
    sprintf(.("%s and %s"), paste(x[-n], collapse = ", "), x[n])
}

.tl_p_text <- function(p) if (p < 0.001) "< .001" else sprintf("= %.3f", p)

# Bulleted list with a label in bold before each sentence. `parts` is a named
# list; the names are keys of the section "label" and empty parts are dropped.
# ES: Lista con una etiqueta en negrita antes de cada oración. `parts` es una lista
# con nombres; los nombres son claves de la sección "label" y se omiten las partes
# vacías.
.tl_labeled <- function(self, title, parts) {
    parts <- lapply(parts, .tl_clean_text)
    parts <- parts[lengths(parts) > 0]
    if (length(parts) == 0)
        return("")
    items <- vapply(names(parts), function(key) sprintf(
        "<b>%s:</b> %s", .tl_html_escape(.tl_text(self, "label", key)),
        .tl_html_escape(paste(parts[[key]], collapse = " "))), character(1))
    .tl_html_block(title, .tl_html_list(items, escape = FALSE), raw = TRUE)
}

.tl_applied <- function(self, parts)
    .tl_labeled(self, .tl_text(self, "label", "applied"), parts)

# Guide of a plot: its six points, and the marks when the plot has some.
# ES: Guía de un gráfico: sus seis puntos, y las marcas cuando las tiene.
.tl_plot_guide <- function(self, title, key) {
    text <- as.list(.tl_text(self, "plot", key))
    names(text) <- c("objective", "x", "y", "marks", "expected", "warning", "decision")
    .tl_labeled(self, sprintf(.tl_text(self, "label", "guide"), title), text)
}

# -----------------------------------------------------------------------------
# .tl_say_desirability()
#
# Declared desirability against what the persons chose. `choices` is
# .tl_choices(), or NULL when there are no answers or they tell only part of the
# comparisons.
# ES: Deseabilidad declarada frente a lo que eligieron las personas. `choices` es
# .tl_choices(), o NULL si no hay respuestas o solo dicen parte de las
# comparaciones.
# -----------------------------------------------------------------------------
.tl_say_desirability <- function(self, found, gap, choices) {
    txt <- function(key) .tl_text(self, "interp", key)
    if (all(is.na(found$range$range)))
        return(NULL)
    wide <- found$range$block[found$range$wide]
    if (length(wide) == 0)
        return(list(result = sprintf(txt("not_wide"), format(gap)), todo = txt("not_wide_todo")))
    said <- lapply(wide, function(b) {
        top <- .tl_top_choices(found$points[found$points$block == b, ], choices)
        if (is.null(top))
            return(NULL)
        rivals <- sprintf(txt("wide_rival"), 100 * top$p, top$rival)
        list(block = b, wins = all(top$p > 0.5),
             text = sprintf(txt("wide_block"), as.integer(b), top$statement[1],
                            .tl_join(self, rivals)))
    })
    said <- Filter(Negate(is.null), said)
    wins <- vapply(said, `[[`, logical(1), "wins")
    list(result = sprintf(txt("wide"), format(gap), .tl_join(self, wide)),
         choices = c(vapply(said, `[[`, character(1), "text"),
                     if (length(said) == 0) NULL
                     else if (!any(wins)) txt("wide_none")
                     else sprintf(txt("wide_wins"), .tl_join(self, vapply(
                         said[wins], function(s) as.character(s$block), character(1))))),
         error = txt("wide_error"), todo = txt("wide_todo"))
}

# How often the most desirable statement of a block is preferred to each of the
# others: data.frame(statement, rival, p), or NULL if two share the first place.
# ES: Con qué frecuencia se prefiere la afirmación más deseable de un bloque a cada
# una de las demás, o NULL si dos comparten el primer lugar.
.tl_top_choices <- function(points, choices) {
    if (is.null(choices))
        return(NULL)
    top <- points$statement[points$value == max(points$value)]
    own <- choices[choices$block == points$block[1] & (choices$a %in% top | choices$b %in% top), ]
    if (length(top) != 1 || nrow(own) == 0 || anyNA(own$p))
        return(NULL)
    first <- own$a == top
    data.frame(statement = top, rival = ifelse(first, own$b, own$a),
               p = ifelse(first, own$p, 1 - own$p), stringsAsFactors = FALSE)
}

.tl_say_choices <- function(self, choices) {
    txt <- function(key) .tl_text(self, "interp", key)
    known <- choices[!is.na(choices$p), ]
    if (nrow(known) == 0)
        return(NULL)
    extreme <- known[known$extreme, ]
    if (nrow(extreme) == 0)
        return(list(result = sprintf(txt("choices_ok"), nrow(known), min(known$p), max(known$p)),
                    meaning = txt("choices_ok_meaning"), error = txt("choices_error")))
    list(result = sprintf(txt("choices"), nrow(extreme), nrow(known),
                          .tl_join(self, paste(extreme$a, extreme$b, sep = " – "))),
         meaning = txt("choices_meaning"), todo = txt("choices_todo"))
}

.tl_fits <- function(fit) is.finite(fit$rmsea) && fit$cfi >= 0.95 && fit$rmsea <= 0.06

.tl_say_fit <- function(self, model) {
    txt <- function(key) .tl_text(self, "interp", key)
    f <- model$fit
    if (!is.finite(f$rmsea))
        return(list(result = txt("fit_none")))
    good <- .tl_fits(f)
    kind <- if (good) "fit_good" else "fit_poor"
    values <- sprintf(txt("fit_values"), as.integer(f$df), f$chisq, .tl_p_text(f$p), f$cfi, f$rmsea,
                      f$lower, f$upper, f$srmr, as.integer(model$n))
    reliability <- if (!is.null(model$scores)) .tl_reliability(model$scores)
    list(result = sprintf(txt(kind), values), meaning = txt(paste0(kind, "_meaning")),
         error = if (!good) txt("fit_poor_error")
             else if (!is.null(reliability))
                 sprintf(txt("fit_good_error"), min(reliability), max(reliability)),
         sample = sprintf(txt("fit_sample"), model$n / model$n_free),
         todo = txt(paste0(kind, "_todo")))
}

# -----------------------------------------------------------------------------
# .tl_say_models()
#
# verdict - named by model: "same", "worse", "better", "equivalent" (the same model
#   written in another way) or "unknown", from .tl_verdict().
# ES: verdict - con el nombre de cada modelo: "same", "worse", "better",
#   "equivalent" (el mismo modelo escrito de otra manera) o "unknown", de
#   .tl_verdict().
# -----------------------------------------------------------------------------
.tl_say_models <- function(self, model, names, verdict) {
    txt <- function(key) .tl_text(self, "interp", key)
    told <- intersect(names(verdict)[verdict %in% c("same", "worse", "better")], names(model$others))
    if (length(told) == 0)
        return(NULL)
    result <- vapply(told, function(m) {
        one <- model$others[[m]]
        if (verdict[[m]] == "same")
            sprintf(txt("model_same"), names[[m]], as.integer(one$n_free), as.integer(model$n_free))
        else sprintf(txt(paste0("model_", verdict[[m]])), names[[m]], one$fit$cfi, model$fit$cfi,
                     one$fit$rmsea, model$fit$rmsea)
    }, character(1))
    without <- verdict[intersect(told, c("simple2", "simple3", "simple5"))]
    lmean <- if ("lmean" %in% told) verdict[["lmean"]] else ""
    list(result = result,
         meaning = c(if (length(without) > 0)
                         txt(if (all(without == "worse")) "traits_needed" else "traits_unneeded"),
                     if (lmean %in% c("same", "better")) txt("lmean_enough")
                     else if (lmean == "worse") txt("lmean_short")),
         error = txt("models_error"), todo = if (lmean == "same") txt("models_todo"))
}

# Declared beforehand: a loss of CFI of more than .010 or a rise of RMSEA of more
# than .015 (Chen, 2007) counts as fitting worse.
# ES: Declarado de antemano: una pérdida de CFI mayor que 0,010 o una subida del
# RMSEA mayor que 0,015 (Chen, 2007) cuenta como peor ajuste.
.tl_verdict <- function(name, fit, irt) {
    if (name == "uc")
        return("equivalent")
    if (is.null(fit) || !all(is.finite(c(fit$cfi, fit$rmsea, irt$cfi, irt$rmsea))))
        return("unknown")
    if (irt$cfi - fit$cfi > 0.010 || fit$rmsea - irt$rmsea > 0.015)
        return("worse")
    if (fit$cfi - irt$cfi > 0.010 || irt$rmsea - fit$rmsea > 0.015)
        return("better")
    "same"
}

.tl_say_correlations <- function(self, correlations, level) {
    txt <- function(key) .tl_text(self, "interp", key)
    known <- correlations[is.finite(correlations$lower) & is.finite(correlations$upper), ]
    if (nrow(known) == 0)
        return(NULL)
    top <- .tl_strongest_correlation(known)
    if (length(top) == 0)
        return(list(result = txt("correlations_none"),
                    meaning = sprintf(txt("correlations_none_meaning"), min(known$lower),
                                      max(known$upper)),
                    error = txt("correlations_error")))
    top <- known[top, ]
    list(result = sprintf(txt("correlations"), top$first, top$second, top$r, format(level),
                          top$lower, top$upper),
         meaning = txt("correlations_meaning"), error = txt("correlations_error"))
}

.tl_say_loadings <- function(self, loadings) {
    txt <- function(key) .tl_text(self, "interp", key)
    flagged <- loadings$statement[nzchar(.tl_loading_flags(loadings))]
    size <- abs(loadings$std)
    most <- which.max(size)
    least <- which.min(size)
    ends <- sprintf(txt("loadings_ends"), loadings$statement[most], loadings$std[most],
                    loadings$statement[least], loadings$std[least])
    share <- sprintf(txt("loadings_share"), 100 * size[most]^2, loadings$statement[most],
                     100 * size[least]^2, loadings$statement[least])
    ok <- length(flagged) == 0
    list(result = c(if (ok) sprintf(txt("loadings_ok"), nrow(loadings))
                    else sprintf(txt("loadings_review"), .tl_join(self, flagged)), ends),
         meaning = c(share, if (!ok) txt("loadings_weak")),
         error = txt("loadings_error"),
         todo = if (ok) sprintf(txt("loadings_ok_todo"), loadings$statement[least])
             else txt("loadings_review_todo"))
}

.tl_say_utilities <- function(self, design, utilities) {
    txt <- function(key) .tl_text(self, "interp", key)
    blocks <- design$blocks[design$usable, , drop = FALSE]
    each <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
        u <- utilities[match(blocks[i, ], utilities$statement), ]
        data.frame(block = design$usable[i], high = u$statement[which.max(u$mean)],
                   low = u$statement[which.min(u$mean)], distance = max(u$mean) - min(u$mean),
                   stringsAsFactors = FALSE)
    }))
    top <- each[which.max(each$distance), ]
    if (nrow(top) == 0)
        return(NULL)
    list(result = sprintf(txt("utilities"), as.integer(top$block), top$high, top$low, top$distance),
         meaning = sprintf(txt("utilities_meaning"), top$high),
         error = if (max(utilities$group) > 1) txt("utilities_error"),
         todo = txt("utilities_todo"))
}

.tl_say_thresholds <- function(self, thresholds) {
    txt <- function(key) .tl_text(self, "interp", key)
    clear <- which(thresholds$lower > 0 | thresholds$upper < 0)
    top <- thresholds[which.max(abs(thresholds$threshold)), ]
    list(result = sprintf(txt("thresholds"), length(clear), nrow(thresholds), top$first, top$second,
                          top$threshold, if (top$threshold < 0) top$first else top$second),
         error = txt("thresholds_error"))
}

.tl_say_residuals <- function(self, blocks) {
    txt <- function(key) .tl_text(self, "interp", key)
    high <- blocks$block[blocks$rms > 0.10]
    top <- blocks[which.max(blocks$rms), ]
    if (length(high) == 0)
        return(list(result = sprintf(txt("residuals_ok"), as.integer(top$block), top$rms),
                    meaning = txt("residuals_ok_meaning"), error = txt("residuals_error")))
    list(result = sprintf(txt("residuals"), .tl_join(self, high), as.integer(top$block), top$rms),
         meaning = txt("residuals_meaning"), todo = txt("residuals_todo"))
}

# `r` - classical and model correlations of each pair of traits; `directions` -
# .tl_directions().
# ES: `r` - correlaciones clásicas y del modelo de cada pareja de rasgos;
# `directions` - .tl_directions().
.tl_say_classical <- function(self, classical, model, directions) {
    txt <- function(key) .tl_text(self, "interp", key)
    if (!all(is.finite(classical)))
        return(NULL)
    kind <- if (directions[["opposite"]] == 0) "classical_same" else "classical_mixed"
    list(result = sprintf(txt("classical"), mean(classical), mean(model)),
         meaning = if (kind == "classical_same") txt(kind)
             else sprintf(txt(kind), directions[["same"]], directions[["opposite"]]),
         error = txt("classical_error"), todo = txt(paste0(kind, "_todo")))
}

# Two scores differ with 95% confidence when they are further apart than 1.96
# times the standard error of their difference, sqrt(2) times that of a score.
# ES: Dos puntuaciones difieren con un 95 % de confianza cuando se separan más de
# 1,96 veces el error estándar de su diferencia, raíz de 2 por el de una
# puntuación.
.tl_say_scores <- function(self, model, opposite) {
    txt <- function(key) .tl_text(self, "interp", key)
    reliability <- .tl_reliability(model$scores)
    se <- sqrt(colMeans(model$scores$se^2, na.rm = TRUE))
    least <- which.min(reliability)
    low <- model$traits[reliability < 0.70]
    margin <- stats::qnorm(0.975) * se
    list(result = sprintf(txt("scores"), .tl_by_trait(self, sprintf("%.2f", reliability), model$traits),
                          model$traits[least], se[least]),
         meaning = sprintf(txt("scores_meaning"), model$traits[least], -margin[least],
                           margin[least], .tl_by_trait(self, sprintf("%.1f", sqrt(2) * margin),
                                                       model$traits)),
         error = txt("scores_error"),
         todo = if (!opposite) txt("ipsative")
             else if (length(low) > 0) sprintf(txt("scores_low_todo"), .tl_join(self, low))
             else txt("scores_ok_todo"))
}

# "0.71 (A), 0.67 (B) and 0.62 (C)".
.tl_by_trait <- function(self, value, traits) .tl_join(self, sprintf("%s (%s)", value, traits))

# Scores of each trait with a reliability of .70 or more among those seen in the
# sample, and the share of persons there: data.frame(trait, from, to, share).
# ES: Puntuaciones de cada rasgo con una fiabilidad de 0,70 o más entre las vistas
# en la muestra, y la proporción de personas que las tienen.
.tl_precise_scores <- function(model) {
    do.call(rbind, lapply(seq_along(model$traits), function(k) {
        x <- model$scores$score[, k]
        x <- x[!is.na(x)]
        one <- model$curve[model$curve$trait == model$traits[k] & model$curve$level >= min(x) &
                               model$curve$level <= max(x), ]
        good <- .tl_precise_range(one$level, one$se)
        if (is.null(good))
            good <- c(NA, NA)
        data.frame(trait = model$traits[k], from = good[1], to = good[2],
                   share = if (anyNA(good)) 0 else mean(x >= good[1] & x <= good[2]),
                   stringsAsFactors = FALSE)
    }))
}

.tl_say_curve <- function(self, precise) {
    txt <- function(key) .tl_text(self, "interp", key)
    each <- ifelse(is.na(precise$from), sprintf(.("%s: at no score"), precise$trait),
                   sprintf(.("%s: from %s to %s"), precise$trait, precise$from, precise$to))
    list(result = sprintf(txt("curve"), paste(each, collapse = "; ")),
         meaning = sprintf(txt("curve_share"), .tl_by_trait(
             self, sprintf("%.0f%%", 100 * precise$share), precise$trait)),
         error = txt("curve_error"), todo = txt("curve_todo"))
}

# -----------------------------------------------------------------------------
# .tl_say_dif() and .tl_say_impact()
#
# One paragraph list per pair of groups. `one` is .tl_compare_groups(); `pair`,
# its name; `usable`, the numbers of the blocks in the panel; `n`, the smallest of
# the two groups.
# ES: Una lista por pareja de grupos. `one` es .tl_compare_groups(); `pair`, su
# nombre; `usable`, los números de los bloques en el panel; `n`, el menor de los
# dos grupos.
# -----------------------------------------------------------------------------
.tl_say_dif <- function(self, one, pair, usable, n) {
    txt <- function(key) .tl_text(self, "group_interp", key)
    p <- one$levels$p[match(c("loadings", "thresholds"), one$levels$level)]
    word <- vapply(p, function(v) txt(if (v < 0.05) "rejected" else "kept"), character(1))
    result <- sprintf(txt("levels"), pair, word[1], .tl_p_text(p[1]), word[2], .tl_p_text(p[2]))
    sample <- sprintf(txt("sample"), as.integer(n))
    if (length(one$flagged) == 0)
        return(list(result = c(result, txt("none")),
                    meaning = txt(if (any(p < 0.05)) "meaning_spread" else "meaning_none"),
                    error = txt("error_none"), sample = sample))
    worst <- one$size[one$size$block %in% one$flagged, ]
    worst <- worst[which.max(worst$size), ]
    tests <- one$blocks[match(one$flagged, one$blocks$block), ]
    loading <- usable[one$flagged[tests$adj_loading < 0.05]]
    list(result = c(result, sprintf(txt("some"), .tl_join(self, usable[one$flagged]), worst$first,
                                    worst$second, 100 * worst$size)),
         meaning = if (length(loading) > 0)
                 sprintf(txt("meaning_loadings"), .tl_join(self, loading))
             else txt("meaning_thresholds"),
         error = txt("error_some"), sample = sample, todo = txt("todo_some"))
}

.tl_say_impact <- function(self, one, pair, level) {
    txt <- function(key) .tl_text(self, "group_interp", key)
    if (one$too_many)
        return(list(result = sprintf(.tl_text(self, "groups", "too_many"), level)))
    clear <- which(one$impact$p < 0.05)
    shift <- one$impact_all$difference - one$impact$difference
    most <- which.max(abs(shift))
    list(result = if (length(clear) == 0) sprintf(txt("means_none"), pair)
             else sprintf(txt("means"), pair, .tl_join(self, sprintf(
                 "%s (%.2f)", one$impact$trait[clear], one$impact$difference[clear]))),
         meaning = if (length(one$flagged) > 0) sprintf(
             txt("means_shift"), one$impact$trait[most], one$impact_all$difference[most],
             one$impact$difference[most]),
         error = txt("means_error"), todo = txt("means_todo"))
}

# -----------------------------------------------------------------------------
# .tl_say_decision()
#
# What use these results allow, which one they do not and what to do next. Every
# reason found is listed, the most important first.
# ES: Qué uso permiten estos resultados, cuál no y qué hacer ahora. Se dan todos los
# motivos encontrados, el más importante primero.
#
# opposite - whether some comparison between traits is of opposite direction.
# ES: opposite - si alguna comparación entre rasgos es de dirección opuesta.
# wide, extreme - blocks of unequal desirability; whether some comparison is
#   answered in the same way by almost everyone.
# ES: wide, extreme - bloques de deseabilidad desigual; si casi todos responden
#   igual alguna comparación.
# -----------------------------------------------------------------------------
.tl_say_decision <- function(self, model, usable, opposite, wide, extreme) {
    txt <- function(key) .tl_text(self, "decision", key)
    join <- function(x) .tl_join(self, x)
    if (is.null(model$scores))
        return(list(not_yet = txt("no_solution")))
    good <- .tl_fits(model$fit) || !is.finite(model$fit$rmsea)
    reliability <- .tl_reliability(model$scores)
    low <- reliability < 0.70
    flagged <- model$loadings$statement[nzchar(.tl_loading_flags(model$loadings))]
    pairs <- model$groups$comparisons
    dif <- sort(unique(usable[unlist(lapply(pairs, `[[`, "flagged"))]))
    many <- vapply(pairs, function(one) one$too_many, logical(1))
    pair_names <- vapply(names(pairs), function(g)
        sprintf(.("%s compared with %s"), g, model$groups$reference), character(1))
    list(
        defensible = if (!good) txt("revise") else c(
            if (opposite) txt("describe") else txt("within"),
            if (any(!many)) sprintf(txt("means"), join(pair_names[!many]))),
        not_yet = c(
            if (length(dif) > 0) sprintf(txt("not_groups"), join(dif)),
            if (any(many)) sprintf(txt("not_means"), join(pair_names[many])),
            if (!opposite) txt("not_rank"),
            if (any(low)) sprintf(txt("not_single"), .tl_by_trait(
                self, sprintf("%.2f", reliability[low]), model$traits[low])),
            txt("not_select")),
        steps = c(
            if (length(dif) > 0) sprintf(txt("next_blocks"), join(dif)),
            if (length(flagged) > 0) sprintf(txt("next_statements"), join(flagged)),
            if (!opposite) txt("next_direction"),
            if (any(low)) sprintf(txt("next_traits"),
                                  join(model$traits[order(reliability)][seq_len(sum(low))])),
            if (length(wide) > 0) sprintf(txt("next_desirability"), join(wide)),
            if (extreme) txt("next_extreme"),
            txt("next_validate")))
}
