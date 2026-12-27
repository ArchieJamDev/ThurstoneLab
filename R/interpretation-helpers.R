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
    .tl_fill(.("{items} and {last}"), items = paste(x[-n], collapse = ", "), last = x[n])
}

.tl_p_text <- function(p) if (p < 0.001) "< .001" else sprintf("= %.3f", p)

# Bulleted list with a label in bold before each sentence. `parts` is a named
# list; the names are keys of the section "label" and empty parts are dropped.
# ES: Lista con una etiqueta en negrita antes de cada oración. `parts` es una lista
# con nombres; los nombres son claves de la sección "label" y se omiten las partes
# vacías.
.tl_labeled <- function(self, parts, ordered = FALSE)
    .tl_md_list(.tl_titled(self, parts), ordered)

# Texts with their title in bold, as Markdown. The names of `parts` are keys of
# the section "label"; a name can be repeated. No long text of the report goes
# without a title.
# ES: Textos con su título en negrita, en Markdown. Los nombres de `parts` son
# claves de la sección "label"; un nombre se puede repetir. Ningún texto largo del
# informe va sin título.
.tl_titled <- function(self, parts) {
    parts <- lapply(parts, .tl_clean_text)
    parts <- parts[lengths(parts) > 0]
    vapply(seq_along(parts), function(i) paste(
        .tl_md_strong(paste0(.tl_text(self, "label", names(parts)[i]), ":")),
        .tl_md_escape(paste(parts[[i]], collapse = " "))), character(1))
}

# The same texts as paragraphs, for those that are read in a row.
# ES: Los mismos textos como párrafos, para los que se leen seguidos.
.tl_titled_paragraphs <- function(self, parts) .tl_md_join(.tl_titled(self, parts))

# Key findings: the findings and the warnings, each under its heading.
# ES: Hallazgos principales: los hallazgos y las advertencias, cada uno con su
# encabezado.
.tl_key_summary <- function(self, findings, warnings) {
    txt <- function(key) .tl_text(self, "key", key)
    .tl_md_join(
        .tl_md_strong(txt("h_findings")), .tl_labeled(self, findings),
        .tl_md_strong(txt("h_warnings")),
        if (length(warnings) > 0) .tl_labeled(self, warnings)
        else .tl_md_escape(txt("none_warnings")))
}

# Gives every text the title of its topic.
# ES: Da a cada texto el título de su tema.
.tl_about <- function(topic, text) stats::setNames(as.character(text), rep(topic, length(text)))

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
        .tl_fill(txt("statement"), trait = t, n = sum(own),
                 reversed = sum(own & used$direction < 0))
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
             else if (nrow(pairs) > 10) .tl_fill(txt("pairs_many"), pairs = nrow(pairs),
                                                 min = min(n), max = max(n))
             else sprintf(txt("pairs"), .tl_series(.tl_fill(
                 txt("pair"), first = traits[pairs[, 1]], second = traits[pairs[, 2]], n = n, opposite = opposite)[n > 0])),
         detail = c(sprintf(txt("statements"), .tl_series(per_trait)),
                    if (any(n == 0)) sprintf(txt("pairs_none"), .tl_join(self, names[n == 0])),
                    if (length(repeated) > 0 && by_text) sprintf(txt("linked"), length(repeated))),
         meaning = if (is.na(share)) NULL
             else if (share == 0) sprintf(txt("same_direction"), nrow(between))
             else .tl_fill(txt(if (share < 0.20) "opposite_few" else "opposite"),
                           opposite = sum(between$opposite), n = nrow(between),
                           share = .tl_num(100 * share, 0)),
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
        .tl_fill(txt("desirable_all"), follow = all_blocks[["follow"]], n = all_blocks[["n"]])
    # Two of every three comparisons, an orientative value.
    # ES: Dos de cada tres comparaciones, un valor orientativo.
    follows <- if (!is.null(all_blocks) && all_blocks[["n"]] >= 6)
        txt(if (all_blocks[["follow"]] >= 2 * all_blocks[["n"]] / 3) "desirable_yes" else "desirable_no")
    wide <- known$block[known$wide]
    if (length(wide) == 0) {
        top <- known[which.max(known$range), ]
        return(list(result = .tl_fill(txt("not_wide"), gap = format(gap),
                                      block = as.integer(top$block), range = .tl_num(top$range, 2)),
                    choices = overall, meaning = follows))
    }
    said <- lapply(wide, function(b) {
        top <- .tl_top_choices(found$points[found$points$block == b, ], choices)
        if (is.null(top))
            return(NULL)
        rivals <- .tl_fill(txt("wide_rival"), share = .tl_num(100 * top$p, 0), rival = top$rival)
        list(block = b, wins = all(top$p > 0.5),
             text = .tl_fill(txt("wide_block"), block = as.integer(b), statement = top$statement[1],
                             rivals = .tl_join(self, rivals)))
    })
    said <- Filter(Negate(is.null), said)
    wins <- vapply(said, `[[`, logical(1), "wins")
    list(result = .tl_fill(txt("wide"), gap = format(gap), blocks = .tl_join(self, wide)),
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
    list(result = if (some) .tl_fill(txt("choices"), extreme = nrow(extreme), n = nrow(known),
                                     pairs = .tl_join(
                 self, paste(extreme$a, extreme$b, sep = " – ")))
             else .tl_fill(txt("choices_ok"), n = nrow(known), min = .tl_num(min(known$p), 2),
                           max = .tl_num(max(known$p), 2)),
         detail = if (nrow(known) > 1) .tl_fill(txt("choices_ends"), first = even$a,
                                                second = even$b, share = .tl_num(100 * even$p, 0),
                                                topfirst = most$a, topsecond = most$b,
                                                topshare = .tl_num(100 * most$p, 0)),
         meaning = c(if (some) txt("choices_meaning"),
                     .tl_fill(txt("choices_middle"), middle = middle, n = nrow(known))),
         todo = if (some) txt("choices_todo"))
}

.tl_fits <- function(fit) is.finite(fit$rmsea) && fit$cfi >= 0.95 && fit$rmsea <= 0.06

.tl_say_fit <- function(self, model) {
    txt <- function(key) .tl_text(self, "interp", key)
    f <- model$fit
    if (!is.finite(f$rmsea))
        return(list(result = txt("fit_none")))
    good <- .tl_fits(f)
    values <- .tl_fill(txt("fit_values"), df = as.integer(f$df), chisq = .tl_num(f$chisq, 1),
                       p = .tl_p_text(f$p), cfi = .tl_num(f$cfi, 3), rmsea = .tl_num(f$rmsea, 3),
                       lower = .tl_num(f$lower, 3), upper = .tl_num(f$upper, 3),
                       srmr = .tl_num(f$srmr, 3), persons = as.integer(model$n))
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
                 .tl_fill(txt("fit_scores"), min = .tl_num(min(reliability), 2),
                          max = .tl_num(max(reliability), 2)),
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
            .tl_fill(txt("model_same"), model = names[[m]], free = as.integer(one$n_free),
                     reference = as.integer(model$n_free))
        else .tl_fill(txt(paste0("model_", verdict[[m]])), model = names[[m]],
                      cfi = .tl_num(one$fit$cfi, 3), refcfi = .tl_num(model$fit$cfi, 3),
                      rmsea = .tl_num(one$fit$rmsea, 3), refrmsea = .tl_num(model$fit$rmsea, 3))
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
                    meaning = .tl_fill(txt("correlations_none_meaning"),
                                       lower = .tl_num(min(known$lower), 2),
                                       upper = .tl_num(max(known$upper), 2))))
    top <- known[.tl_strongest_correlation(known), ]
    # The strongest first, and no more than six: the table has them all.
    # ES: La más fuerte primero, y no más de seis: la tabla las tiene todas.
    said <- known[clear, ][order(-abs(known$r[clear])), ]
    said <- said[seq_len(min(6, nrow(said))), ]
    ends <- ifelse(known$r > 0, known$upper, known$lower)
    near <- which(abs(ends) >= 0.90)
    list(result = sprintf(txt("correlations"), .tl_series(.tl_fill(
             txt("correlation"), first = said$first, second = said$second, r = .tl_num(said$r, 2),
             lower = .tl_num(said$lower, 2), upper = .tl_num(said$upper, 2)))),
         detail = if (!all(clear)) sprintf(txt("correlations_unclear"), .tl_join(
             self, paste(known$first, known$second, sep = " – ")[!clear])),
         meaning = .tl_fill(txt("correlations_top"), first = top$first, second = top$second,
                            share = .tl_num(100 * top$r^2, 0)),
         todo = if (length(near) > 0) .tl_fill(txt("correlations_high"), first = known$first[near],
                                               second = known$second[near],
                                               limit = .tl_num(ends[near], 2)))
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
    reasons <- vapply(flagged, function(i) .tl_fill(txt(paste0("flag_", flags[i])),
                                                    statement = loadings$statement[i],
                                                           loading = .tl_num(loadings$std[i], 2)), character(1))
    contrary <- loadings$statement[flags == "contrary"]
    weak <- loadings$statement[flags %in% c("low", "imprecise")]
    low <- traits[which.min(average)]
    list(result = if (length(flagged) == 0) sprintf(txt("loadings_ok"), nrow(loadings))
             else sprintf(txt("loadings_review"), .tl_join(self, reasons)),
         detail = sprintf(txt("loadings_traits"), .tl_series(.tl_fill(
             txt("loadings_trait"), trait = traits, average = .tl_num(average, 2),
             weakest = loadings$statement[weakest],
             loading = .tl_num(loadings$std[weakest], 2)))),
         meaning = c(.tl_fill(txt("loadings_share"), share = .tl_num(100 * size[most]^2, 0),
                              statement = loadings$statement[most],
                              lowshare = .tl_num(100 * size[least]^2, 0),
                              lowstatement = loadings$statement[least]),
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
    list(result = .tl_fill(txt("utilities"), block = as.integer(top$block), high = top$high,
                           low = top$low, distance = .tl_num(top$distance, 2)),
         detail = .tl_fill(txt("utilities_count"), n = sum(each$distance > 1), blocks = nrow(each)),
         meaning = .tl_fill(txt("utilities_meaning"), high = top$high, low = top$low),
         todo = if (top$distance > 1) .tl_fill(txt("utilities_todo"), high = top$high,
                                               low = top$low))
}

.tl_say_thresholds <- function(self, thresholds) {
    txt <- function(key) .tl_text(self, "interp", key)
    clear <- which(thresholds$lower > 0 | thresholds$upper < 0)
    top <- thresholds[which.max(abs(thresholds$threshold)), ]
    list(result = .tl_fill(txt("thresholds"), clear = length(clear), n = nrow(thresholds),
                           first = top$first, second = top$second,
                           threshold = .tl_num(top$threshold, 2),
                           winner = if (top$threshold < 0) top$first else top$second),
         meaning = if (length(clear) < nrow(thresholds)) sprintf(txt("thresholds_even"), .tl_join(
             self, paste(thresholds$first, thresholds$second, sep = " – ")[
                 setdiff(seq_len(nrow(thresholds)), clear)])))
}

.tl_say_residuals <- function(self, blocks) {
    txt <- function(key) .tl_text(self, "interp", key)
    high <- blocks$block[blocks$rms > 0.10]
    top <- blocks[which.max(blocks$rms), ]
    if (length(high) == 0)
        return(list(result = .tl_fill(txt("residuals_ok"), block = as.integer(top$block),
                                      residual = .tl_num(top$rms, 3)),
                    meaning = txt("residuals_ok_meaning")))
    list(result = .tl_fill(txt("residuals"), blocks = .tl_join(self, high),
                           block = as.integer(top$block), residual = .tl_num(top$rms, 3)),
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
    list(result = .tl_fill(txt("classical"), classical = .tl_num(mean(classical), 2),
                           model = .tl_num(mean(model), 2)),
         detail = if (length(model) > 1) .tl_fill(txt("classical_pair"), first = pairs[top, 1],
                                                  second = pairs[top, 2],
                                                  classical = .tl_num(classical[top], 2),
                                                  model = .tl_num(model[top], 2)),
         meaning = if (mixed)
                 .tl_fill(txt("classical_mixed"), opposite = directions[["opposite"]],
                          same = directions[["same"]])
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
    list(result = .tl_fill(txt("scores"),
                           reliabilities = .tl_by_trait(self, sprintf("%.2f", reliability), model$traits),
                           trait = model$traits[least], se = .tl_num(se[least], 2)),
         detail = sprintf(txt("scores_share"),
                          .tl_by_trait(self, sprintf(.("%.0f%%"), 100 * clear), model$traits)),
         meaning = .tl_fill(txt("scores_meaning"), trait = model$traits[least],
                            lower = .tl_num(-margin[least], 1),
                            upper = .tl_num(margin[least], 1),
                            distances = .tl_by_trait(self, sprintf("%.1f", sqrt(2) * margin),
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
                   .tl_fill(.("{trait}: from {from} to {to}"), trait = precise$trait,
                            from = precise$from, to = precise$to))
    list(result = sprintf(txt("curve"), paste(each, collapse = "; ")),
         detail = sprintf(txt("curve_worst"), .tl_join(self, .tl_fill(
             txt("curve_at"), score = .tl_num(precise$worst, 1), trait = precise$trait,
             se = .tl_num(precise$worst_se, 2)))),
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
    list(result = .tl_fill(txt("profile"), row = as.integer(person), traits = .tl_series(.tl_fill(
             txt("profile_trait"), trait = traits, score = .tl_num(score, 2),
             lower = .tl_num(score - z * se, 2), upper = .tl_num(score + z * se, 2),
             share = .tl_num(100 * below, 0)))),
         detail = if (length(c(high, low)) == 0) txt("profile_no_side")
             else .tl_fill(txt("profile_side"), high = names(high), low = names(low)),
         meaning = if (any(clear)) sprintf(txt("profile_differ"), .tl_series(.tl_fill(
                 txt("profile_higher"), first = traits[first[clear]], second = traits[second[clear]])))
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
    result <- .tl_fill(txt("levels"), groups = groups$pair, loadings = word[1],
                       ploadings = .tl_p_text(p[1]), thresholds = word[2], pthresholds = .tl_p_text(p[2]))
    sample <- sprintf(txt("sample"), as.integer(n))
    if (length(one$flagged) == 0)
        return(list(result = c(result, txt("none")),
                    meaning = txt(if (any(p < 0.05)) "meaning_spread" else "meaning_none"),
                    sample = sample))
    each <- vapply(one$flagged, function(b) {
        size <- one$size[one$size$block == b, ]
        top <- size[which.max(abs(size$difference)), ]
        more <- if (top$difference > 0) c(top$first, top$second) else c(top$second, top$first)
        .tl_fill(txt("some_block"), block = as.integer(usable[b]), group = groups$level,
                 preferred = more[1], other = more[2],
                 points = .tl_num(100 * abs(top$difference), 0), reference = groups$reference)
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
    each <- ifelse(d$difference > 0, .tl_fill(txt("mean_up"), trait = d$trait,
                                              difference = .tl_num(d$difference, 2),
                                              lower = .tl_num(d$lower, 2),
                                              upper = .tl_num(d$upper, 2)),
                   .tl_fill(txt("mean_down"), trait = d$trait,
                            difference = .tl_num(-d$difference, 2), lower = .tl_num(-d$upper, 2),
                            upper = .tl_num(-d$lower, 2)))
    spread <- abs(log(d$sd)) > stats::qnorm(0.975) * d$sd_se / d$sd
    more <- d$trait[spread & d$sd > 1]
    less <- d$trait[spread & d$sd < 1]
    shift <- one$impact_all$difference - d$difference
    most <- which.max(abs(shift))
    list(result = if (any(clear)) .tl_fill(txt("means"), groups = groups$pair,
                                           reference = groups$reference,
                                           means = .tl_series(each[clear]))
             else sprintf(txt("means_none"), groups$pair),
         detail = c(if (!all(clear)) .tl_fill(txt("means_unclear"),
                                              traits = .tl_join(self, d$trait[!clear]),
                                             limit = .tl_num(max(abs(c(d$lower[!clear], d$upper[!clear]))), 2)),
                    if (length(more) > 0)
                        .tl_fill(txt("means_spread"), traits = .tl_join(self, more),
                                 group = groups$level),
                    if (length(less) > 0)
                        .tl_fill(txt("means_tight"), traits = .tl_join(self, less),
                                 group = groups$level)),
         meaning = if (length(one$flagged) > 0) .tl_fill(
             txt("means_shift"), trait = d$trait[most],
             all = .tl_num(one$impact_all$difference[most], 2),
             without = .tl_num(d$difference[most], 2)))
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
        return(list(not_yet = txt(if (is.null(model$crowd)) "no_solution" else "no_scores")))
    good <- .tl_fits(model$fit) || !is.finite(model$fit$rmsea)
    reliability <- .tl_reliability(model$scores)
    low <- reliability < 0.70
    flagged <- model$loadings$statement[nzchar(.tl_loading_flags(model$loadings))]
    pairs <- model$groups$comparisons
    dif <- sort(unique(usable[unlist(lapply(pairs, `[[`, "flagged"))]))
    many <- vapply(pairs, function(one) one$too_many, logical(1))
    pair_names <- vapply(names(pairs), function(g)
        .tl_fill(.("{group} compared with {reference}"), group = g,
                 reference = model$groups$reference), character(1))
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
             else .tl_fill(txt("reach"), min = .tl_num(min(reach), 2),
                           mintrait = names(reach)[which.min(reach)],
                           max = .tl_num(max(reach), 2), maxtrait = names(reach)[which.max(reach)],
                           average = .tl_num(average, 2)),
         meaning = if (!met) .tl_fill(txt("reach_unmet"), gap = .tl_num(target - average, 2),
                                      target = .tl_num(target, 2))
             else c(sprintf(txt("reach_met"), target),
                    if (length(low) > 0) sprintf(txt("reach_low_traits"), .tl_join(self, low))),
         todo = c(
             if (!met && !opposite) txt("reach_same"),
             if (regular && is.null(needed)) txt("reach_blocks_none")
             else if (regular && needed$blocks > now)
                 .tl_fill(txt("reach_blocks"), blocks = as.integer(needed$blocks),
                          more = as.integer(needed$blocks - now),
                          reliability = .tl_num(needed$reliability, 2))
             else if (regular && needed$blocks < now)
                 .tl_fill(txt("reach_blocks_fewer"), blocks = as.integer(needed$blocks),
                          fewer = as.integer(now - needed$blocks),
                          reliability = .tl_num(needed$reliability, 2),
                          average = .tl_num(average, 2),
                          now = as.integer(now))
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
                .tl_fill(txt("sizes_found"), persons = as.integer(chosen$n), usable = chosen$usable,
                         samples = as.integer(chosen$samples),
                         error = .tl_num(chosen$error, 3), accepted = format(accepted)),
                if (is.na(advice$below)) txt(if (length(sizes) == 1) "sizes_only" else "sizes_first")
                else sprintf(txt("sizes_between"), as.integer(advice$below)))
            else c(.tl_fill(txt("sizes_none"), persons = as.integer(last$n), usable = last$usable,
                            samples = as.integer(last$samples)),
                   if (!is.null(last$error))
                       .tl_fill(txt("sizes_none_error"), error = .tl_num(last$error, 3),
                                accepted = format(accepted))),
        detail = if (several) .tl_fill(
            txt("sizes_error"), persons = as.integer(first$n), max = as.integer(top$n),
            from = .tl_num(first$loading$error, 3),
            to = .tl_num(top$loading$error, 3), rfrom = .tl_num(first$r$error, 3),
            rto = .tl_num(top$r$error, 3)),
        meaning = c(
            if (!is.null(top)) {
                one <- if (is.null(chosen)) top else chosen
                .tl_fill(txt("sizes_half"), persons = as.integer(one$n),
                         margin = .tl_num(1.96 * one$loading$error, 2))
            },
            if (several) .tl_fill(txt(if (gain < 0.05) "sizes_scores" else "sizes_scores_gain"),
                                  from = .tl_num(real(first), 2), to = .tl_num(real(top), 2)),
            if (!is.null(first) && reported - real(first) >= 0.02)
                .tl_fill(txt("sizes_optimistic"), persons = as.integer(first$n),
                         reported = .tl_num(reported, 2), real = .tl_num(real(first), 2))),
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
    list(result = c(.tl_fill(txt("recovery"), persons = as.integer(one$n),
                             bias = .tl_num(100 * top$bias, 1), trait = top$trait),
                    sprintf(txt("recovery_cover"), 100 * one$loading$coverage)),
         detail = .tl_fill(txt("recovery_worst"), statement = worst$statement,
                           true = .tl_num(worst$true, 2), lower = .tl_num(worst$lower, 2),
                           upper = .tl_num(worst$upper, 2)),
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
        if (ends[1] == ends[2]) ends[1] else .tl_fill(txt("compare_span"), from = ends[1],
                                                      to = ends[2])
    }
    saves <- designs$needed[linked] < designs$needed[pair]
    list(result = c(.tl_fill(txt("compare"), statements = as.integer(n_statements),
                             target = .tl_num(target, 2), design = best$name,
                             minutes = .tl_num(best$needed, 1)),
                    .tl_fill(txt("compare_whole"), minutes = .tl_num(best$minutes, 1),
                             reliability = .tl_num(best$reliability, 2))),
         detail = c(.tl_fill(txt("compare_minutes"), target = .tl_num(target, 2),
                             designs = .tl_series(.tl_fill(
                        txt("compare_one"), design = designs$name[order],
                        minutes = .tl_num(designs$needed[order], 1)))),
                    if (length(linked) > 0) .tl_fill(
                        txt("compare_link"),
                        reliability = span(designs$reliability[linked] - designs$reliability[pair], 2),
                        minutes = span(designs$minutes[linked] - designs$minutes[pair], 1))),
         meaning = c(if (length(linked) > 0)
                         if (all(saves)) txt("compare_link_yes")
                         else if (!any(saves)) txt("compare_link_no")
                         else sprintf(txt("compare_link_some"),
                                      .tl_series(designs$name[linked[saves]])),
                     if (!is.null(second) && second$needed < 1.1 * best$needed)
                         sprintf(txt("compare_close"), second$name),
                     if (all(designs$opposite == 0)) txt("compare_same")),
         todo = .tl_fill(txt("compare_todo"), two = format(seconds[1]), three = format(seconds[2]),
                         four = format(seconds[3])))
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
             if (more) .tl_fill(txt("no_persons"), average = .tl_num(average, 2),
                                target = .tl_num(target, 2)),
             txt("no_validity")),
         steps = c(
             if (!opposite) txt("step_direction"),
             if (more && !is.null(needed)) sprintf(txt("step_blocks"), as.integer(needed$blocks)),
             if (!simulated) txt("step_run") else if (!found) txt("step_larger"),
             .tl_fill(txt("step_pessimistic"),
                      low = .tl_num(max(0.1, assumed$loadings[1] - 0.10), 2),
                      high = .tl_num(max(0.2, assumed$loadings[2] - 0.10), 2)),
             txt("step_pilot")))
}
