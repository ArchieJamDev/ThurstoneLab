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
# (result, detail, meaning, sample, todo); .tl_labeled() writes it as a list with
# those labels. Nothing is estimated here, and every sentence depends on the
# data: what holds for any data is in help-texts.R. `self` only gives the
# language.
# ES: Cada .tl_say_*() convierte resultados ya calculados en una lista con nombres
# de oraciones (result, detail, meaning, sample, todo); .tl_labeled() la escribe
# como lista con esas etiquetas. Aquí no se estima nada, y toda oración depende de
# los datos: lo que vale para cualquier dato está en help-texts.R. `self` solo da
# el idioma.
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
    .tl_html_block(title, .tl_html_list(.tl_titled(self, parts), escape = FALSE), raw = TRUE)
}

# Texts with their title in bold, already escaped. The names of `parts` are keys
# of the section "label"; a name can be repeated. No long text of the report goes
# without a title.
# ES: Textos con su título en negrita, ya escapados. Los nombres de `parts` son
# claves de la sección "label"; un nombre se puede repetir. Ningún texto largo del
# informe va sin título.
.tl_titled <- function(self, parts) vapply(seq_along(parts), function(i) sprintf(
    "<b>%s:</b> %s", .tl_html_escape(.tl_text(self, "label", names(parts)[i])),
    .tl_html_escape(paste(parts[[i]], collapse = " "))), character(1))

# The same texts as paragraphs, for those that are read in a row.
# ES: Los mismos textos como párrafos, para los que se leen seguidos.
.tl_titled_paragraphs <- function(self, title, parts) {
    parts <- lapply(parts, .tl_clean_text)
    .tl_html_block(title, .tl_titled(self, parts[lengths(parts) > 0]), escape = FALSE)
}

# Gives every text the title of its topic.
# ES: Da a cada texto el título de su tema.
.tl_about <- function(topic, text) stats::setNames(as.character(text), rep(topic, length(text)))

.tl_applied <- function(self, parts)
    .tl_labeled(self, .tl_text(self, "label", "applied"), parts)

# Pieces that already have commas inside, apart from each other.
# ES: Partes que ya llevan comas dentro, separadas entre sí.
.tl_series <- function(x) paste(x, collapse = "; ")

# -----------------------------------------------------------------------------
# .tl_say_design()
#
# What is compared with what, and what that lets the scores recover.
# ES: Qué se compara con qué, y qué permite recuperar en las puntuaciones.
#
# by_text - whether the design is declared as text, which can hold one column per
#   statement and block.
# ES: by_text - si el diseño se declara como texto, que admite una columna por
#   afirmación y bloque.
# -----------------------------------------------------------------------------
.tl_say_design <- function(self, design, by_text) {
    txt <- function(key) .tl_text(self, "interp", key)
    traits <- design$traits
    used <- design$statements[design$statements$times > 0, , drop = FALSE]
    per_trait <- vapply(traits, function(t) {
        own <- used$trait == t
        sprintf(txt("statement"), t, sum(own), sum(own & used$direction < 0))
    }, character(1))
    between <- design$pairs[design$pairs$between, , drop = FALSE]
    trait_of <- function(x) match(used$trait[match(x, used$statement)], traits)
    a <- trait_of(between$a)
    b <- trait_of(between$b)
    pairs <- if (length(traits) < 2) matrix(0L, 0, 2) else .tl_trait_pairs(length(traits))
    pairs <- cbind(pmin(pairs[, 1], pairs[, 2]), pmax(pairs[, 1], pairs[, 2]))
    at <- match(paste(pmin(a, b), pmax(a, b)), paste(pairs[, 1], pairs[, 2]))
    n <- tabulate(at, nrow(pairs))
    opposite <- tabulate(at[between$opposite], nrow(pairs))
    names <- paste(traits[pairs[, 1]], traits[pairs[, 2]], sep = " – ")
    share <- if (nrow(between) > 0) mean(between$opposite) else NA
    repeated <- used$statement[used$times > 1]
    alone <- n > 0 & opposite == 0
    list(result = if (nrow(pairs) == 0) NULL
             else if (nrow(pairs) > 10) sprintf(txt("pairs_many"), nrow(pairs), min(n), max(n))
             else sprintf(txt("pairs"), .tl_series(sprintf(
                 txt("pair"), traits[pairs[, 1]], traits[pairs[, 2]], n, opposite)[n > 0])),
         detail = c(sprintf(txt("statements"), .tl_series(per_trait)),
                    if (any(n == 0)) sprintf(txt("pairs_none"), .tl_join(self, names[n == 0])),
                    if (length(repeated) > 0 && by_text) sprintf(txt("linked"), length(repeated))),
         meaning = if (is.na(share)) NULL
             else if (share == 0) sprintf(txt("same_direction"), nrow(between))
             else sprintf(txt(if (share < 0.20) "opposite_few" else "opposite"),
                          sum(between$opposite), nrow(between), 100 * share),
         todo = c(if (length(repeated) > 0 && !by_text)
                      sprintf(txt("linked_boxes"), .tl_join(self, repeated)),
                  if (any(n == 0)) txt("design_never"),
                  if (any(alone)) sprintf(txt("design_direction"), .tl_join(self, names[alone]))))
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
    known <- found$range[!is.na(found$range$range), ]
    if (nrow(known) == 0)
        return(NULL)
    all_blocks <- .tl_follows_desirability(found$points, choices)
    overall <- if (!is.null(all_blocks))
        sprintf(txt("desirable_all"), all_blocks[["follow"]], all_blocks[["n"]])
    # Two of every three comparisons, an orientative value.
    # ES: Dos de cada tres comparaciones, un valor orientativo.
    follows <- if (!is.null(all_blocks) && all_blocks[["n"]] >= 6)
        txt(if (all_blocks[["follow"]] >= 2 * all_blocks[["n"]] / 3) "desirable_yes" else "desirable_no")
    wide <- known$block[known$wide]
    if (length(wide) == 0) {
        top <- known[which.max(known$range), ]
        return(list(result = sprintf(txt("not_wide"), format(gap), as.integer(top$block), top$range),
                    choices = overall, meaning = follows))
    }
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
                         said[wins], function(s) as.character(s$block), character(1)))),
                     overall),
         meaning = follows, todo = sprintf(txt("wide_todo"), .tl_join(self, wide)))
}

# Comparisons of statements with different values, and in how many of them most
# persons chose the one with the highest value; NULL if there are none.
# ES: Comparaciones de afirmaciones con valores distintos, y en cuántas la mayoría
# eligió la de valor más alto; NULL si no hay ninguna.
.tl_follows_desirability <- function(points, choices) {
    if (is.null(choices))
        return(NULL)
    value <- function(x) points$value[match(x, points$statement)]
    gap <- value(choices$a) - value(choices$b)
    ok <- !is.na(gap) & gap != 0 & !is.na(choices$p)
    if (!any(ok))
        return(NULL)
    c(follow = sum((choices$p[ok] - 0.5) * gap[ok] > 0), n = sum(ok))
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
    far <- abs(known$p - 0.5)
    even <- known[which.min(far), ]
    most <- known[which.max(far), ]
    middle <- sum(known$p >= 0.2 & known$p <= 0.8)
    some <- nrow(extreme) > 0
    list(result = if (some) sprintf(txt("choices"), nrow(extreme), nrow(known), .tl_join(
                 self, paste(extreme$a, extreme$b, sep = " – ")))
             else sprintf(txt("choices_ok"), nrow(known), min(known$p), max(known$p)),
         detail = if (nrow(known) > 1) sprintf(txt("choices_ends"), even$a, even$b, 100 * even$p,
                                               most$a, most$b, 100 * most$p),
         meaning = c(if (some) txt("choices_meaning"),
                     sprintf(txt("choices_middle"), middle, nrow(known))),
         todo = if (some) txt("choices_todo"))
}

.tl_fits <- function(fit) is.finite(fit$rmsea) && fit$cfi >= 0.95 && fit$rmsea <= 0.06

.tl_say_fit <- function(self, model) {
    txt <- function(key) .tl_text(self, "interp", key)
    f <- model$fit
    if (!is.finite(f$rmsea))
        return(list(result = txt("fit_none")))
    good <- .tl_fits(f)
    values <- sprintf(txt("fit_values"), as.integer(f$df), f$chisq, .tl_p_text(f$p), f$cfi, f$rmsea,
                      f$lower, f$upper, f$srmr, as.integer(model$n))
    reliability <- if (!is.null(model$scores)) .tl_reliability(model$scores)
    persons <- model$n / model$n_free
    list(result = sprintf(txt(if (good) "fit_good" else "fit_poor"), values),
         detail = c(if (f$cfi < 0.95) sprintf(txt("fit_low_cfi"), 0.95 - f$cfi),
                    if (f$rmsea > 0.06) sprintf(txt("fit_high_rmsea"), f$rmsea - 0.06)
                    else if (is.finite(f$upper))
                        sprintf(txt(if (f$upper <= 0.06) "fit_upper_ok" else "fit_upper_high"), f$upper),
                    if (good && f$p < 0.05) sprintf(txt("fit_p"), as.integer(model$n))),
         meaning = if (!good) txt("fit_poor_meaning")
             else if (!is.null(reliability) && min(reliability) < 0.70)
                 sprintf(txt("fit_scores"), min(reliability), max(reliability)),
         sample = sprintf(txt(if (persons < 5) "fit_sample_low" else "fit_sample"), persons),
         todo = if (!good) txt("fit_poor_todo"))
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
         todo = if (lmean == "same") txt("models_todo"))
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

.tl_say_correlations <- function(self, correlations) {
    txt <- function(key) .tl_text(self, "interp", key)
    known <- correlations[is.finite(correlations$lower) & is.finite(correlations$upper), ]
    if (nrow(known) == 0)
        return(NULL)
    clear <- known$lower > 0 | known$upper < 0
    if (!any(clear))
        return(list(result = txt("correlations_none"),
                    meaning = sprintf(txt("correlations_none_meaning"), min(known$lower),
                                      max(known$upper))))
    top <- known[.tl_strongest_correlation(known), ]
    # The strongest first, and no more than six: the table has them all.
    # ES: La más fuerte primero, y no más de seis: la tabla las tiene todas.
    said <- known[clear, ][order(-abs(known$r[clear])), ]
    said <- said[seq_len(min(6, nrow(said))), ]
    ends <- ifelse(known$r > 0, known$upper, known$lower)
    near <- which(abs(ends) >= 0.90)
    list(result = sprintf(txt("correlations"), .tl_series(sprintf(
             txt("correlation"), said$first, said$second, said$r, said$lower, said$upper))),
         detail = if (!all(clear)) sprintf(txt("correlations_unclear"), .tl_join(
             self, paste(known$first, known$second, sep = " – ")[!clear])),
         meaning = sprintf(txt("correlations_top"), top$first, top$second, 100 * top$r^2),
         todo = if (length(near) > 0) sprintf(txt("correlations_high"), known$first[near],
                                              known$second[near], ends[near]))
}

.tl_say_loadings <- function(self, loadings, reliability = NULL) {
    txt <- function(key) .tl_text(self, "interp", key)
    flags <- .tl_loading_flags(loadings)
    flagged <- which(nzchar(flags))
    size <- abs(loadings$std)
    most <- which.max(size)
    least <- which.min(size)
    traits <- unique(loadings$trait)
    average <- vapply(traits, function(t) mean(size[loadings$trait == t]), numeric(1))
    weakest <- vapply(traits, function(t) {
        own <- which(loadings$trait == t)
        own[which.min(size[own])]
    }, integer(1))
    reasons <- vapply(flagged, function(i) sprintf(txt(paste0("flag_", flags[i])),
                                                   loadings$statement[i], loadings$std[i]), character(1))
    contrary <- loadings$statement[flags == "contrary"]
    weak <- loadings$statement[flags %in% c("low", "imprecise")]
    low <- traits[which.min(average)]
    list(result = if (length(flagged) == 0) sprintf(txt("loadings_ok"), nrow(loadings))
             else sprintf(txt("loadings_review"), .tl_join(self, reasons)),
         detail = sprintf(txt("loadings_traits"), .tl_series(sprintf(
             txt("loadings_trait"), traits, average, loadings$statement[weakest],
             loadings$std[weakest]))),
         meaning = c(sprintf(txt("loadings_share"), 100 * size[most]^2, loadings$statement[most],
                             100 * size[least]^2, loadings$statement[least]),
                     if (length(traits) > 1 && !is.null(reliability) &&
                             low == names(reliability)[which.min(reliability)])
                         sprintf(txt("loadings_least"), low)),
         todo = if (length(flagged) == 0) sprintf(txt("loadings_ok_todo"), loadings$statement[least])
             else c(if (length(contrary) > 0)
                        sprintf(txt("loadings_contrary_todo"), .tl_join(self, contrary)),
                    if (length(weak) > 0)
                        sprintf(txt("loadings_weak_todo"), .tl_join(self, weak))))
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
         detail = sprintf(txt("utilities_count"), sum(each$distance > 1), nrow(each)),
         meaning = sprintf(txt("utilities_meaning"), top$high, top$low),
         todo = if (top$distance > 1) sprintf(txt("utilities_todo"), top$high, top$low))
}

.tl_say_thresholds <- function(self, thresholds) {
    txt <- function(key) .tl_text(self, "interp", key)
    clear <- which(thresholds$lower > 0 | thresholds$upper < 0)
    top <- thresholds[which.max(abs(thresholds$threshold)), ]
    list(result = sprintf(txt("thresholds"), length(clear), nrow(thresholds), top$first, top$second,
                          top$threshold, if (top$threshold < 0) top$first else top$second),
         meaning = if (length(clear) < nrow(thresholds)) sprintf(txt("thresholds_even"), .tl_join(
             self, paste(thresholds$first, thresholds$second, sep = " – ")[
                 setdiff(seq_len(nrow(thresholds)), clear)])))
}

.tl_say_residuals <- function(self, blocks) {
    txt <- function(key) .tl_text(self, "interp", key)
    high <- blocks$block[blocks$rms > 0.10]
    top <- blocks[which.max(blocks$rms), ]
    if (length(high) == 0)
        return(list(result = sprintf(txt("residuals_ok"), as.integer(top$block), top$rms),
                    meaning = txt("residuals_ok_meaning")))
    list(result = sprintf(txt("residuals"), .tl_join(self, high), as.integer(top$block), top$rms),
         meaning = txt("residuals_meaning"), todo = sprintf(txt("residuals_todo"), .tl_join(self, high)))
}

# `classical` and `model` are the correlations of each pair of traits, `pairs`
# their names, and `directions` is .tl_directions().
# ES: `classical` y `model` son las correlaciones de cada pareja de rasgos, `pairs`
# sus nombres, y `directions` es .tl_directions().
.tl_say_classical <- function(self, classical, model, pairs, directions) {
    txt <- function(key) .tl_text(self, "interp", key)
    if (!all(is.finite(classical)))
        return(NULL)
    mixed <- directions[["opposite"]] > 0
    top <- which.max(abs(classical - model))
    list(result = sprintf(txt("classical"), mean(classical), mean(model)),
         detail = if (length(model) > 1) sprintf(txt("classical_pair"), pairs[top, 1], pairs[top, 2],
                                                 classical[top], model[top]),
         meaning = if (mixed)
                 sprintf(txt("classical_mixed"), directions[["opposite"]], directions[["same"]])
             else sprintf(txt("classical_same"), directions[["same"]]),
         todo = txt(if (mixed) "classical_mixed_todo" else "classical_same_todo"))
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
    clear <- colMeans(abs(model$scores$score) > stats::qnorm(0.975) * model$scores$se, na.rm = TRUE)
    list(result = sprintf(txt("scores"), .tl_by_trait(self, sprintf("%.2f", reliability), model$traits),
                          model$traits[least], se[least]),
         detail = sprintf(txt("scores_share"),
                          .tl_by_trait(self, sprintf(.("%.0f%%"), 100 * clear), model$traits)),
         meaning = sprintf(txt("scores_meaning"), model$traits[least], -margin[least],
                           margin[least], .tl_by_trait(self, sprintf("%.1f", sqrt(2) * margin),
                                                       model$traits)),
         todo = if (!opposite) txt("ipsative")
             else if (length(low) > 0) sprintf(txt("scores_low_todo"), .tl_join(self, low))
             else sprintf(txt("scores_ok_todo"), length(reliability)))
}

# "0.71 (A), 0.67 (B) and 0.62 (C)".
.tl_by_trait <- function(self, value, traits) .tl_join(self, sprintf("%s (%s)", value, traits))

# Scores of each trait with a reliability of .70 or more among those seen in the
# sample, and the share of persons there: data.frame(trait, from, to, worst,
# worst_se, share); `worst` is where the error is largest.
# ES: Puntuaciones de cada rasgo con una fiabilidad de 0,70 o más entre las vistas
# en la muestra, y la proporción de personas que las tienen. `worst` es donde el
# error es mayor.
.tl_precise_scores <- function(model) {
    do.call(rbind, lapply(seq_along(model$traits), function(k) {
        x <- model$scores$score[, k]
        x <- x[!is.na(x)]
        one <- model$curve[model$curve$trait == model$traits[k] & model$curve$level >= min(x) &
                               model$curve$level <= max(x), ]
        good <- .tl_precise_range(one$level, one$se)
        if (is.null(good))
            good <- c(NA, NA)
        top <- which.max(one$se)
        data.frame(trait = model$traits[k], from = good[1], to = good[2],
                   worst = one$level[top], worst_se = one$se[top],
                   share = if (anyNA(good)) 0 else mean(x >= good[1] & x <= good[2]),
                   stringsAsFactors = FALSE)
    }))
}

.tl_say_curve <- function(self, precise) {
    txt <- function(key) .tl_text(self, "interp", key)
    never <- is.na(precise$from)
    part <- !never & precise$share < 1
    each <- ifelse(never, sprintf(.("%s: at no score"), precise$trait),
                   sprintf(.("%s: from %s to %s"), precise$trait, precise$from, precise$to))
    list(result = sprintf(txt("curve"), paste(each, collapse = "; ")),
         detail = sprintf(txt("curve_worst"), .tl_join(self, sprintf(
             txt("curve_at"), precise$worst, precise$trait, precise$worst_se))),
         meaning = sprintf(txt("curve_share"), .tl_by_trait(
             self, sprintf(.("%.0f%%"), 100 * precise$share), precise$trait)),
         todo = c(if (any(never)) sprintf(txt("curve_none_todo"), .tl_join(self, precise$trait[never])),
                  if (any(part)) sprintf(txt("curve_some_todo"), .tl_join(self, precise$trait[part]))))
}

# -----------------------------------------------------------------------------
# .tl_say_profile()
#
# One person: `score` and `se` of each trait, and `below`, the share of the sample
# with a lower score. Two traits differ when their distance exceeds the error of
# a difference, as if the errors of both were independent.
# ES: Una persona: `score` y `se` de cada rasgo, y `below`, la parte de la muestra
# con una puntuación menor. Dos rasgos difieren cuando su distancia supera el error
# de una diferencia, como si los errores de ambos fueran independientes.
# -----------------------------------------------------------------------------
.tl_say_profile <- function(self, person, traits, score, se, below) {
    txt <- function(key) .tl_text(self, "interp", key)
    z <- stats::qnorm(0.975)
    high <- traits[score > z * se]
    low <- traits[score < -z * se]
    pairs <- .tl_trait_pairs(length(traits))
    gap <- score[pairs[, 1]] - score[pairs[, 2]]
    clear <- abs(gap) > z * sqrt(se[pairs[, 1]]^2 + se[pairs[, 2]]^2)
    first <- ifelse(gap > 0, pairs[, 1], pairs[, 2])
    second <- ifelse(gap > 0, pairs[, 2], pairs[, 1])
    names <- function(x) if (length(x) == 0) txt("none") else .tl_join(self, x)
    list(result = sprintf(txt("profile"), as.integer(person), .tl_series(sprintf(
             txt("profile_trait"), traits, score, score - z * se, score + z * se, 100 * below))),
         detail = if (length(c(high, low)) == 0) txt("profile_no_side")
             else sprintf(txt("profile_side"), names(high), names(low)),
         meaning = if (any(clear)) sprintf(txt("profile_differ"), .tl_series(sprintf(
                 txt("profile_higher"), traits[first[clear]], traits[second[clear]])))
             else txt("profile_flat"))
}

# -----------------------------------------------------------------------------
# .tl_say_dif() and .tl_say_impact()
#
# One paragraph list per pair of groups. `one` is .tl_compare_groups(); `groups`,
# list(pair: its name, level, reference); `usable`, the numbers of the blocks in the panel; `n`, the smallest of
# the two groups.
# ES: Una lista por pareja de grupos. `one` es .tl_compare_groups(); `groups`,
# list(pair: su nombre, level, reference); `usable`, los números de los bloques en el panel; `n`, el menor de los
# dos grupos.
# -----------------------------------------------------------------------------
.tl_say_dif <- function(self, one, groups, usable, n) {
    txt <- function(key) .tl_text(self, "group_interp", key)
    p <- one$levels$p[match(c("loadings", "thresholds"), one$levels$level)]
    word <- vapply(p, function(v) txt(if (v < 0.05) "rejected" else "kept"), character(1))
    result <- sprintf(txt("levels"), groups$pair, word[1], .tl_p_text(p[1]), word[2], .tl_p_text(p[2]))
    sample <- sprintf(txt("sample"), as.integer(n))
    if (length(one$flagged) == 0)
        return(list(result = c(result, txt("none")),
                    meaning = txt(if (any(p < 0.05)) "meaning_spread" else "meaning_none"),
                    sample = sample))
    each <- vapply(one$flagged, function(b) {
        size <- one$size[one$size$block == b, ]
        top <- size[which.max(abs(size$difference)), ]
        more <- if (top$difference > 0) c(top$first, top$second) else c(top$second, top$first)
        sprintf(txt("some_block"), as.integer(usable[b]), groups$level, more[1], more[2],
                100 * abs(top$difference), groups$reference)
    }, character(1))
    tests <- one$blocks[match(one$flagged, one$blocks$block), ]
    loading <- usable[one$flagged[tests$adj_loading < 0.05]]
    names <- .tl_join(self, usable[one$flagged])
    list(result = c(result, sprintf(txt("some"), names)), detail = each,
         meaning = if (length(loading) > 0)
                 sprintf(txt("meaning_loadings"), .tl_join(self, loading))
             else txt("meaning_thresholds"),
         sample = sample, todo = sprintf(txt("todo_some"), names))
}

.tl_say_impact <- function(self, one, groups) {
    txt <- function(key) .tl_text(self, "group_interp", key)
    if (one$too_many)
        return(list(result = sprintf(.tl_text(self, "groups", "too_many"), groups$level)))
    d <- one$impact
    clear <- d$p < 0.05
    each <- ifelse(d$difference > 0, sprintf(txt("mean_up"), d$trait, d$difference, d$lower, d$upper),
                   sprintf(txt("mean_down"), d$trait, -d$difference, -d$upper, -d$lower))
    spread <- abs(log(d$sd)) > stats::qnorm(0.975) * d$sd_se / d$sd
    more <- d$trait[spread & d$sd > 1]
    less <- d$trait[spread & d$sd < 1]
    shift <- one$impact_all$difference - d$difference
    most <- which.max(abs(shift))
    list(result = if (any(clear)) sprintf(txt("means"), groups$pair, groups$reference,
                                          .tl_series(each[clear]))
             else sprintf(txt("means_none"), groups$pair),
         detail = c(if (!all(clear)) sprintf(txt("means_unclear"), .tl_join(self, d$trait[!clear]),
                                             max(abs(c(d$lower[!clear], d$upper[!clear])))),
                    if (length(more) > 0)
                        sprintf(txt("means_spread"), .tl_join(self, more), groups$level),
                    if (length(less) > 0)
                        sprintf(txt("means_tight"), .tl_join(self, less), groups$level)),
         meaning = if (length(one$flagged) > 0) sprintf(
             txt("means_shift"), d$trait[most], one$impact_all$difference[most], d$difference[most]))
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
            sprintf(txt("not_select"), as.integer(model$n))),
        steps = c(
            if (length(dif) > 0) sprintf(txt("next_blocks"), join(dif)),
            if (length(flagged) > 0) sprintf(txt("next_statements"), join(flagged)),
            if (!opposite) txt("next_direction"),
            if (any(low)) sprintf(txt("next_traits"),
                                  join(model$traits[order(reliability)][seq_len(sum(low))])),
            if (length(wide) > 0) sprintf(txt("next_desirability"), join(wide)),
            if (extreme) txt("next_extreme"),
            sprintf(txt("next_validate"), as.integer(model$n))))
}

# -----------------------------------------------------------------------------
# Simulation and sample size. `reach` is the reliability of each trait with known
# parameters; `needed` is .tl_blocks_needed(), or NULL.
# ES: Simulación y tamaño muestral. `reach` es la fiabilidad de cada rasgo con los
# parámetros conocidos; `needed` es .tl_blocks_needed(), o NULL.
# -----------------------------------------------------------------------------
.tl_say_reach <- function(self, design, reach, target, needed, regular) {
    txt <- function(key) .tl_text(self, "plan_interp", key)
    average <- mean(reach)
    # Compared as they are shown, with two decimals.
    # ES: Se comparan como se muestran, con dos decimales.
    low <- names(reach)[round(reach, 2) < target]
    met <- round(average, 2) >= target
    now <- nrow(design$blocks)
    opposite <- .tl_directions(design)[["opposite"]] > 0
    list(result = if (max(reach) - min(reach) < 0.02) sprintf(txt("reach_flat"), average)
             else sprintf(txt("reach"), min(reach), names(reach)[which.min(reach)],
                          max(reach), names(reach)[which.max(reach)], average),
         meaning = if (!met) sprintf(txt("reach_unmet"), target - average, target)
             else c(sprintf(txt("reach_met"), target),
                    if (length(low) > 0) sprintf(txt("reach_low_traits"), .tl_join(self, low))),
         todo = c(
             if (!met && !opposite) txt("reach_same"),
             if (regular && is.null(needed)) txt("reach_blocks_none")
             else if (regular && needed$blocks > now)
                 sprintf(txt("reach_blocks"), as.integer(needed$blocks),
                         as.integer(needed$blocks - now), needed$reliability)
             else if (regular && needed$blocks < now)
                 sprintf(txt("reach_blocks_fewer"), as.integer(needed$blocks),
                         as.integer(now - needed$blocks), needed$reliability, average,
                         as.integer(now))
             else if (!met && opposite)
                 sprintf(txt("reach_longer"), .tl_longer(average, target))))
}

# `advice` is .tl_size_advice(); `accepted` is the error that the user accepts.
# ES: `advice` es .tl_size_advice(); `accepted` es el error que admite el usuario.
.tl_say_sizes <- function(self, sizes, verdicts, advice, accepted) {
    txt <- function(key) .tl_text(self, "plan_interp", key)
    known <- Filter(function(one) !is.null(one$error), sizes)
    last <- sizes[[length(sizes)]]
    chosen <- if (!is.na(advice$n))
        sizes[[match(advice$n, vapply(sizes, `[[`, numeric(1), "n"))]]
    first <- if (length(known) > 0) known[[1]]
    top <- if (length(known) > 0) known[[length(known)]]
    real <- function(one) mean(one$trait$reliability)
    several <- length(known) > 1
    gain <- if (several) real(top) - real(first) else 0
    reported <- if (!is.null(first)) mean(first$trait$reported)
    list(
        result = if (!is.null(chosen)) c(
                sprintf(txt("sizes_found"), as.integer(chosen$n), chosen$usable, as.integer(chosen$samples),
                        chosen$error, format(accepted)),
                if (is.na(advice$below)) txt(if (length(sizes) == 1) "sizes_only" else "sizes_first")
                else sprintf(txt("sizes_between"), as.integer(advice$below)))
            else c(sprintf(txt("sizes_none"), as.integer(last$n), last$usable, as.integer(last$samples)),
                   if (!is.null(last$error))
                       sprintf(txt("sizes_none_error"), last$error, format(accepted))),
        detail = if (several) sprintf(
            txt("sizes_error"), as.integer(first$n), as.integer(top$n), first$loading$error,
            top$loading$error, first$r$error, top$r$error),
        meaning = c(
            if (!is.null(top)) {
                one <- if (is.null(chosen)) top else chosen
                sprintf(txt("sizes_half"), as.integer(one$n), 1.96 * one$loading$error)
            },
            if (several) sprintf(txt(if (gain < 0.05) "sizes_scores" else "sizes_scores_gain"),
                                 real(first), real(top)),
            if (!is.null(first) && reported - real(first) >= 0.02)
                sprintf(txt("sizes_optimistic"), as.integer(first$n), reported, real(first))),
        todo = if (!is.null(chosen)) sprintf(txt("sizes_todo"), as.integer(chosen$n))
            else if (verdicts[length(verdicts)] == "usable") txt("sizes_todo_design")
            else if (!is.na(advice$guess)) sprintf(txt("sizes_guess"), as.integer(advice$guess))
            else txt("sizes_todo_more"))
}

.tl_say_recovery <- function(self, one) {
    txt <- function(key) .tl_text(self, "plan_interp", key)
    trait <- one$trait
    top <- trait[which.max(abs(trait$bias)), ]
    wrong <- trait$trait[abs(trait$bias) > 0.10]
    width <- one$statement$upper - one$statement$lower
    worst <- one$statement[which.max(width), ]
    list(result = c(sprintf(txt("recovery"), as.integer(one$n), 100 * top$bias, top$trait),
                    sprintf(txt("recovery_cover"), 100 * one$loading$coverage)),
         detail = sprintf(txt("recovery_worst"), worst$statement, worst$true, worst$lower, worst$upper),
         meaning = c(if (length(wrong) == 0) txt("recovery_ok")
                     else sprintf(txt("recovery_bias"), .tl_join(self, wrong)),
                     if (max(width) > 0.40) txt("recovery_weak")))
}

# `designs` has the names of .tl_compare_designs() and `name` and `needed`, the minutes
# for the target reliability.
# ES: `designs` tiene los nombres de .tl_compare_designs() y `name` y `needed`, los
# minutos para la fiabilidad buscada.
.tl_say_designs <- function(self, designs, target, seconds, n_statements) {
    txt <- function(key) .tl_text(self, "plan_interp", key)
    order <- order(designs$needed)
    best <- designs[order[1], ]
    second <- if (nrow(designs) > 1) designs[order[2], ]
    # Each linked design next to the same one without the extra blocks.
    # ES: Cada diseño enlazado junto al mismo sin los bloques adicionales.
    linked <- which(designs$linked & !designs$own)
    pair <- vapply(linked, function(i)
        which(designs$size == designs$size[i] & !designs$linked & !designs$own)[1], integer(1))
    linked <- linked[!is.na(pair)]
    pair <- pair[!is.na(pair)]
    span <- function(x, digits) {
        # Without this, a tiny loss would read -0.00.
        # ES: Sin esto, una pérdida mínima se leería -0.00.
        ends <- sprintf(paste0("%+.", digits, "f"), round(range(x), digits) + 0)
        if (ends[1] == ends[2]) ends[1] else sprintf(txt("compare_span"), ends[1], ends[2])
    }
    saves <- designs$needed[linked] < designs$needed[pair]
    list(result = c(sprintf(txt("compare"), as.integer(n_statements), target, best$name,
                            best$needed),
                    sprintf(txt("compare_whole"), best$minutes, best$reliability)),
         detail = c(sprintf(txt("compare_minutes"), target, .tl_series(sprintf(
                        txt("compare_one"), designs$name[order], designs$needed[order]))),
                    if (length(linked) > 0) sprintf(
                        txt("compare_link"),
                        span(designs$reliability[linked] - designs$reliability[pair], 2),
                        span(designs$minutes[linked] - designs$minutes[pair], 1))),
         meaning = c(if (length(linked) > 0)
                         if (all(saves)) txt("compare_link_yes")
                         else if (!any(saves)) txt("compare_link_no")
                         else sprintf(txt("compare_link_some"),
                                      .tl_series(designs$name[linked[saves]])),
                     if (!is.null(second) && second$needed < 1.1 * best$needed)
                         sprintf(txt("compare_close"), second$name),
                     if (all(designs$opposite == 0)) txt("compare_same")),
         todo = sprintf(txt("compare_todo"), format(seconds[1]), format(seconds[2]),
                        format(seconds[3])))
}

.tl_say_plan <- function(self, design, reach, target, needed, advice, simulated, assumed) {
    txt <- function(key) .tl_text(self, "plan_interp", key)
    average <- mean(reach)
    opposite <- .tl_directions(design)[["opposite"]] > 0
    more <- round(average, 2) < target
    found <- simulated && !is.na(advice$n)
    list(defensible = if (found) sprintf(txt("use_plan"), as.integer(advice$n)) else txt("use_design"),
         not_yet = c(
             if (!found) sprintf(txt("no_size"), txt(if (simulated) "no_size_found" else "no_size_run")),
             if (more) sprintf(txt("no_persons"), average, target),
             txt("no_validity")),
         steps = c(
             if (!opposite) txt("step_direction"),
             if (more && !is.null(needed)) sprintf(txt("step_blocks"), as.integer(needed$blocks)),
             if (!simulated) txt("step_run") else if (!found) txt("step_larger"),
             sprintf(txt("step_pessimistic"), max(0.1, assumed$loadings[1] - 0.10),
                     max(0.2, assumed$loadings[2] - 0.10)),
             txt("step_pilot")))
}
