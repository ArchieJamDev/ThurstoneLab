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
# Comparison between groups: invariance of the statements, blocks that work
# differently (DIF) and differences in the traits.
# ES: Comparación entre grupos: invarianza de las afirmaciones, bloques que
# funcionan distinto (DIF) y diferencias en los rasgos.
#
# Each group is estimated on its own, without making any parameter equal to those of
# the other groups (the strategy that worked best in Lee, Joo & Stark, 2021). Two things
# do come from the solution of all the persons, if it can be used: the search
# starts from it, and a unique variance that it kept at 0.05 is kept in every group. In
# simulations the starting point did not change the result
# (validation/group_designs.R). A variance that is kept cannot show a difference.
# In each group the traits have mean 0 and standard
# deviation 1, so if the statements work the same, the two sets of parameters
# differ only in what the traits explain: a loading is multiplied by the ratio
# of standard deviations of its trait, and a threshold moves with the
# differences of trait means. The module looks for the means and standard
# deviations that bring both sets closest and tests what is left over with the
# sampling covariance that lavaan gives.
# ES: Cada grupo se estima por separado, sin igualar ningún parámetro a los de los
# demás grupos (la estrategia que mejor funcionó en Lee, Joo y Stark, 2021). Dos cosas
# sí vienen de la solución de todas las personas, si se puede usar: la búsqueda
# empieza en ella, y una varianza única que ella mantuvo en 0,05 se mantiene en todos
# los grupos. En simulaciones, el punto de partida no cambió el resultado
# (validation/group_designs.R). Una varianza mantenida no puede mostrar una diferencia.
# En cada grupo los rasgos tienen media 0 y
# desviación 1, así que, si las afirmaciones funcionan igual, los dos juegos de
# parámetros solo difieren en lo que explican los rasgos: una carga se multiplica
# por la razón de desviaciones de su rasgo, y un umbral se desplaza con las
# diferencias de medias. El módulo busca las medias y desviaciones que más acercan
# ambos juegos y contrasta lo que queda con la covarianza muestral que da lavaan.
#
# A block only tells which statement is preferred to which. If every statement of
# a block became more attractive in one group by the same amount, no answer would
# change; so a difference belongs to the block and its comparisons, and cannot be
# assigned to one statement.
# ES: Un bloque solo dice qué afirmación se prefiere a cuál. Si todas las de un
# bloque fueran más atractivas en un grupo en la misma medida, ninguna respuesta
# cambiaría; por eso una diferencia es del bloque y sus comparaciones, y no se
# puede atribuir a una afirmación.
#
# validation/group_comparison.R compares the differences with a joint model in lavaan,
# and validation/group_designs.R checks false alarms, detection and coverage in many
# designs.
# ES: validation/group_comparison.R compara las diferencias con un modelo conjunto en
# lavaan, y validation/group_designs.R comprueba falsas alarmas, detección y cobertura
# en muchos diseños.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_group_values()
#
# Parameters of one group in units that do not depend on the statement whose
# unique variance is fixed: loadings and thresholds over the root of the mean
# unique variance of their linked group, and logarithms of the ratios of unique
# variances. `covariance` follows with the delta method.
# ES: Parámetros de un grupo en unidades que no dependen de la afirmación cuya
# varianza única está fija: cargas y umbrales entre la raíz de la varianza única
# media de su grupo enlazado, y logaritmos de las razones entre varianzas únicas.
# `covariance` sale del método delta.
#
# Output: list(value, covariance, kind ("loading", "unique", "threshold"), no:
#   number of the statement or comparison, block: its row in input$blocks,
#   unique: scaled unique variances, correlation: of the traits).
# -----------------------------------------------------------------------------
.tl_group_values <- function(model, input) {
    n <- length(input$statements)
    m <- nrow(input$pairs)
    linked <- .tl_block_groups(input$blocks)
    block <- vapply(seq_len(n), function(i) which(rowSums(input$blocks == i) > 0)[1], integer(1))
    scale <- linked[block]
    pair_scale <- linked[input$pairs$block]
    first <- .tl_first_of_group(input$blocks)
    ratio <- setdiff(seq_len(n), union(.tl_fixed_unique(input$blocks), first))

    a <- model$pars$loading
    u <- model$pars$unique
    t <- model$pars$threshold
    size <- as.vector(tapply(u, scale, mean))
    count <- as.vector(table(scale))
    # Derivatives with respect to (loadings, unique variances, thresholds).
    # ES: Derivadas respecto a (cargas, varianzas únicas, umbrales).
    by_unique <- function(value, of) outer(seq_along(value), seq_len(n), function(r, i)
        ifelse(of[r] == scale[i], -value[r] / (2 * size[of[r]] * count[of[r]]), 0))
    a_scaled <- a / sqrt(size[scale])
    t_scaled <- t / sqrt(size[pair_scale])
    d_ratio <- matrix(0, length(ratio), n)
    d_ratio[cbind(seq_along(ratio), ratio)] <- 1 / u[ratio]
    d_ratio[cbind(seq_along(ratio), first[scale[ratio]])] <- -1 / u[first[scale[ratio]]]
    d <- rbind(
        cbind(diag(1 / sqrt(size[scale]), n), by_unique(a_scaled, scale), matrix(0, n, m)),
        cbind(matrix(0, length(ratio), n), d_ratio, matrix(0, length(ratio), m)),
        cbind(matrix(0, m, n), by_unique(t_scaled, pair_scale), diag(1 / sqrt(size[pair_scale]), m)))
    k <- seq_len(2 * n + m)
    list(value = c(a_scaled, log(u[ratio] / u[first[scale[ratio]]]), t_scaled),
         covariance = d %*% model$covariance[k, k] %*% t(d),
         kind = rep(c("loading", "unique", "threshold"), c(n, length(ratio), m)),
         no = c(seq_len(n), ratio, seq_len(m)),
         block = c(block, block[ratio], input$pairs$block),
         unique = u / size[scale], correlation = model$correlation)
}

# -----------------------------------------------------------------------------
# .tl_group_distance()
#
# Trait means and standard deviations of the second group, with the first at 0 and
# 1, that bring the parameters in `rows` closest. Each block is weighted by the
# inverse of its own covariance; the whole covariance, too noisy to invert, only
# enters the standard errors and the test, as the ULSMV estimator does. The test is
# scaled and shifted (Asparouhov & Muthén, 2010).
# ES: Medias y desviaciones de los rasgos del segundo grupo, con el primero en 0 y
# 1, que más acercan los parámetros de `rows`. Cada bloque pesa según la inversa
# de su propia covarianza; la covarianza completa, demasiado ruidosa para
# invertirla, solo entra en los errores estándar y en el contraste, como hace el
# estimador ULSMV. El contraste está escalado y desplazado (Asparouhov y Muthén,
# 2010).
#
# Output: list(rows: the ones used, sd, mean, influence: derivative of c(sd, mean) with respect to
#   the values of both groups, one after the other; distance, u: matrix of the
#   quadratic form of the distance, df, converged).
# -----------------------------------------------------------------------------
.tl_group_distance <- function(first, second, input, rows) {
    # With linked blocks, a threshold may need a loading that is not in `rows`.
    # ES: Con bloques enlazados, un umbral puede necesitar una carga que no está en
    # `rows`.
    there <- first$no[rows][first$kind[rows] == "loading"]
    pair <- ifelse(first$kind[rows] == "threshold", first$no[rows], NA)
    rows <- rows[is.na(pair) | (input$pairs$first[pair] %in% there &
                                    input$pairs$second[pair] %in% there)]
    kind <- first$kind[rows]
    no <- first$no[rows]
    p <- length(rows)
    n_traits <- length(input$traits)
    a_row <- match(seq_along(input$statements), ifelse(kind == "loading", no, NA))
    is_a <- which(kind == "loading")
    is_t <- which(kind == "threshold")
    trait_a <- input$trait[no[is_a]]
    i <- input$pairs$first[no[is_t]]
    j <- input$pairs$second[no[is_t]]
    with_mean <- length(is_t) > 0
    x <- c(first$value[rows], second$value[rows])
    v <- matrix(0, 2 * p, 2 * p)
    v[seq_len(p), seq_len(p)] <- first$covariance[rows, rows]
    v[p + seq_len(p), p + seq_len(p)] <- second$covariance[rows, rows]
    same <- c(first$block[rows], first$block[rows] + nrow(input$blocks))
    w <- solve(v * outer(same, same, `==`))

    # Prediction and derivatives of the values of both groups.
    # ES: Predicción y derivadas de los valores de ambos grupos.
    predict <- function(par) {
        common <- par[seq_len(p)]
        s <- par[p + seq_len(n_traits)]
        moved <- common
        moved[is_a] <- common[is_a] * s[trait_a]
        d <- diag(p)
        d[cbind(is_a, is_a)] <- s[trait_a]
        by_sd <- matrix(0, p, n_traits)
        by_sd[cbind(is_a, trait_a)] <- common[is_a]
        by_mean <- NULL
        if (with_mean) {
            mu <- par[p + n_traits + seq_len(n_traits)]
            a <- common[a_row]
            moved[is_t] <- common[is_t] - a[i] * mu[input$trait[i]] + a[j] * mu[input$trait[j]]
            d[cbind(is_t, a_row[i])] <- -mu[input$trait[i]]
            d[cbind(is_t, a_row[j])] <- mu[input$trait[j]]
            by_mean <- matrix(0, p, n_traits)
            by_mean[cbind(is_t, input$trait[i])] <- -a[i]
            at <- cbind(is_t, input$trait[j])
            by_mean[at] <- by_mean[at] + a[j]
        }
        list(value = c(common, moved),
             d = rbind(cbind(diag(p), matrix(0, p, n_traits * (1 + with_mean))),
                       cbind(d, by_sd, by_mean)))
    }
    par <- c(first$value[rows], rep(1, n_traits), if (with_mean) rep(0, n_traits))
    converged <- FALSE
    for (iteration in 1:50) {
        now <- predict(par)
        weighted <- w %*% now$d
        step <- solve(crossprod(now$d, weighted), crossprod(weighted, x - now$value))
        par <- par + as.vector(step)
        if (max(abs(step)) < 1e-8) {
            converged <- TRUE
            break
        }
    }
    now <- predict(par)
    weighted <- w %*% now$d
    gain <- solve(crossprod(now$d, weighted), t(weighted))
    u <- w - weighted %*% gain
    impact <- p + seq_len(n_traits * (1 + with_mean))
    list(rows = rows, sd = par[p + seq_len(n_traits)],
         mean = if (with_mean) par[p + n_traits + seq_len(n_traits)],
         influence = gain[impact, , drop = FALSE], covariance = v,
         distance = sum((x - now$value) * (w %*% (x - now$value))),
         u = u, df = p - length(impact), converged = converged)
}

# Scaled and shifted test of a quadratic form.
# ES: Contraste escalado y desplazado de una forma cuadrática.
.tl_shifted_test <- function(distance, u, covariance, df) {
    uv <- u %*% covariance
    one <- sum(diag(uv))
    two <- sum(uv * t(uv))
    chisq <- distance * sqrt(df / two) + df - sqrt(df * one^2 / two)
    data.frame(chisq = max(chisq, 0), df = df, p = stats::pchisq(chisq, df, lower.tail = FALSE))
}

# -----------------------------------------------------------------------------
# .tl_group_levels()
#
# Test of equal loadings (with their unique variances) and, on top of it, of
# equal thresholds.
# ES: Contraste de cargas iguales (con sus varianzas únicas) y, sobre él, de
# umbrales iguales.
# -----------------------------------------------------------------------------
.tl_group_levels <- function(first, second, input, rows) {
    metric <- rows[first$kind[rows] != "threshold"]
    a <- .tl_group_distance(first, second, input, metric)
    b <- .tl_group_distance(first, second, input, rows)
    at <- match(metric, rows)
    at <- c(at, at + length(rows))
    u <- b$u
    u[at, at] <- u[at, at] - a$u
    rbind(data.frame(level = "loadings", .tl_shifted_test(a$distance, a$u, a$covariance, a$df)),
          data.frame(level = "thresholds", .tl_shifted_test(
              b$distance - a$distance, u, b$covariance, b$df - a$df)))
}

# -----------------------------------------------------------------------------
# .tl_block_dif()
#
# Difference of one block between the groups once the traits are on the scale
# given by the other blocks (`anchors`), with a Wald test for its loadings and
# unique variances and another for its thresholds.
# ES: Diferencia de un bloque entre los grupos una vez que los rasgos están en la
# escala que dan los demás bloques (`anchors`), con un contraste de Wald para sus
# cargas y varianzas únicas y otro para sus umbrales.
# -----------------------------------------------------------------------------
.tl_block_dif <- function(first, second, input, valid, block, anchors) {
    fit <- .tl_group_distance(first, second, input, valid[first$block[valid] %in% anchors])
    from <- fit$rows
    rows <- valid[first$block[valid] == block]
    p <- length(first$value)
    one <- function(k) {
        d1 <- numeric(p)
        by <- numeric(nrow(fit$influence))
        n_traits <- length(input$traits)
        no <- first$no[k]
        if (first$kind[k] == "loading") {
            s <- fit$sd[input$trait[no]]
            expected <- first$value[k] * s
            d1[k] <- s
            by[input$trait[no]] <- first$value[k]
        } else if (first$kind[k] == "unique") {
            expected <- first$value[k]
            d1[k] <- 1
        } else {
            i <- c(input$pairs$first[no], input$pairs$second[no])
            sign <- c(-1, 1)
            mu <- fit$mean[input$trait[i]]
            expected <- first$value[k] + sum(sign * first$value[i] * mu)
            d1[k] <- 1
            d1[i] <- sign * mu
            for (q in 1:2)
                by[n_traits + input$trait[i[q]]] <- by[n_traits + input$trait[i[q]]] +
                    sign[q] * first$value[i[q]]
        }
        list(difference = second$value[k] - expected, d1 = d1, by = by)
    }
    each <- lapply(rows, one)
    difference <- vapply(each, function(e) e$difference, numeric(1))
    by <- t(vapply(each, function(e) e$by, numeric(nrow(fit$influence))))
    g1 <- -t(vapply(each, function(e) e$d1, numeric(p)))
    g2 <- matrix(0, length(rows), p)
    g2[cbind(seq_along(rows), rows)] <- 1
    half <- seq_along(from)
    g1[, from] <- g1[, from] - by %*% fit$influence[, half]
    g2[, from] <- g2[, from] - by %*% fit$influence[, length(from) + half]
    v <- g1 %*% first$covariance %*% t(g1) + g2 %*% second$covariance %*% t(g2)
    wald <- function(at) {
        chisq <- sum(difference[at] * solve(v[at, at, drop = FALSE], difference[at]))
        c(chisq, length(at), stats::pchisq(chisq, length(at), lower.tail = FALSE))
    }
    is_t <- first$kind[rows] == "threshold"
    a <- wald(which(!is_t))
    b <- wald(which(is_t))
    data.frame(block = block, chisq_loading = a[1], df_loading = a[2], p_loading = a[3],
               chisq_threshold = b[1], df_threshold = b[2], p_threshold = b[3])
}

# -----------------------------------------------------------------------------
# .tl_find_dif()
#
# Blocks that differ in each pair of groups. They would bend the scale of the
# traits, so they are taken out of the anchors one at a time, from the clearest,
# until none is left with an adjusted p below .05 or half of the blocks are out. The
# adjustment (Holm) covers both tests of all the blocks in all the pairs of groups, so
# comparing more groups does not give more false alarms.
# ES: Bloques que difieren en cada pareja de grupos. Torcerían la escala de los
# rasgos, así que salen de las anclas de uno en uno, desde el más claro, hasta que
# ninguno queda con una p ajustada menor que 0,05 o ha salido la mitad. El ajuste
# (Holm) abarca los dos contrastes de todos los bloques en todas las parejas de grupos,
# así que comparar más grupos no da más falsas alarmas.
#
# Input: first, others - .tl_group_values() of the reference and a named list with those
#   of the other groups.
# Output: one element per group: list(tests, flagged), or the error that stopped it,
#   which leaves that pair out of the adjustment.
# ES: Salida: un elemento por grupo: list(tests, flagged), o el error que lo detuvo, que
#   deja a esa pareja fuera del ajuste.
# -----------------------------------------------------------------------------
.tl_find_dif <- function(first, others, input, checkpoint = function() NULL) {
    n_blocks <- nrow(input$blocks)
    all_blocks <- seq_len(n_blocks)
    # A checkpoint before each block, out of the tryCatch(): jamovi stops the run with an
    # error, which must not be taken as a pair that cannot be compared.
    # ES: Un punto de control antes de cada bloque, fuera del tryCatch(): jamovi detiene el
    # cálculo con un error, que no debe tomarse por una pareja que no se puede comparar.
    test <- function(second, flagged) {
        valid <- .tl_comparable(first, second)
        tests <- list()
        for (b in all_blocks) {
            checkpoint()
            one <- tryCatch(.tl_block_dif(first, second, input, valid, b,
                                          setdiff(all_blocks, c(flagged, b))),
                            error = function(e) e)
            if (inherits(one, "error"))
                return(one)
            tests[[b]] <- one
        }
        list(flagged = flagged, tests = do.call(rbind, tests))
    }
    found <- lapply(others, test, flagged = integer(0))
    repeat {
        good <- names(found)[!vapply(found, inherits, logical(1), "error")]
        p <- unlist(lapply(found[good], function(f) c(f$tests$p_loading, f$tests$p_threshold)))
        adjusted <- array(stats::p.adjust(p, "holm"), c(n_blocks, 2, length(good)))
        again <- character(0)
        for (g in good) {
            one <- found[[g]]
            one$tests$adj_loading <- adjusted[, 1, match(g, good)]
            one$tests$adj_threshold <- adjusted[, 2, match(g, good)]
            found[[g]] <- one
            smallest <- pmin(one$tests$adj_loading, one$tests$adj_threshold)
            smallest[one$flagged] <- 1
            if (min(smallest) < 0.05 && length(one$flagged) < floor(n_blocks / 2))
                again <- c(again, g)
        }
        if (length(again) == 0)
            return(found)
        for (g in again) {
            one <- found[[g]]
            clear <- pmax(-log(one$tests$p_loading), -log(one$tests$p_threshold))
            clear[one$flagged] <- -Inf
            found[[g]] <- test(others[[g]], c(one$flagged, which.max(clear)))
        }
    }
}

# Parameters that can be compared. A unique variance kept at 0.05 has no error, so it
# cannot. ES: Parámetros que se pueden comparar. Una varianza única mantenida en 0,05
# no tiene error, así que no se puede.
.tl_comparable <- function(first, second)
    which(diag(first$covariance) > 1e-10 & diag(second$covariance) > 1e-10)

# -----------------------------------------------------------------------------
# .tl_compare_groups()
#
# Whole comparison of two groups. `dif` is the element of .tl_find_dif() for this
# pair; without it, the pair is taken as the only one.
# ES: Comparación completa de dos grupos. `dif` es el elemento de .tl_find_dif() de
# esta pareja; sin él, la pareja se toma como la única.
#
# Output: list(levels, blocks (one row per block with its adjusted p), impact
#   (anchors only), impact_all (every block as equal), flagged, too_many).
# -----------------------------------------------------------------------------
.tl_compare_groups <- function(first, second, input, level = 0.95,
                               dif = .tl_find_dif(first, list(second = second), input)[[1]]) {
    if (inherits(dif, "error"))
        stop(dif)
    valid <- .tl_comparable(first, second)
    n_blocks <- nrow(input$blocks)
    all_blocks <- seq_len(n_blocks)
    tests <- dif$tests
    flagged <- dif$flagged
    significant <- which(pmin(tests$adj_loading, tests$adj_threshold) < 0.05)
    anchors <- setdiff(all_blocks, union(flagged, significant))
    too_many <- length(anchors) <= n_blocks / 2
    impact <- function(blocks) {
        fit <- .tl_group_distance(first, second, input, valid[first$block[valid] %in% blocks])
        se <- sqrt(diag(fit$influence %*% fit$covariance %*% t(fit$influence)))
        n_traits <- length(input$traits)
        z <- stats::qnorm(1 - (1 - level) / 2)
        mean_se <- se[n_traits + seq_len(n_traits)]
        data.frame(trait = input$traits, difference = fit$mean, se = mean_se,
                   lower = fit$mean - z * mean_se, upper = fit$mean + z * mean_se,
                   p = 2 * stats::pnorm(-abs(fit$mean / mean_se)), sd = fit$sd,
                   sd_se = se[seq_len(n_traits)], stringsAsFactors = FALSE)
    }
    everything <- impact(all_blocks)
    chosen <- if (too_many) everything else impact(anchors)
    tests$flagged <- seq_len(n_blocks) %in% significant
    list(levels = .tl_group_levels(first, second, input, valid), blocks = tests,
         impact = chosen, impact_all = everything, flagged = significant, too_many = too_many,
         size = .tl_dif_size(first, second, input, chosen))
}

# -----------------------------------------------------------------------------
# .tl_dif_size()
#
# Size of the difference in each comparison: how much the probability of
# preferring the first statement changes between groups for persons with the same
# traits, on average over the persons of both groups (`difference`, signed; second
# group minus first).
# ES: Tamaño de la diferencia en cada comparación: cuánto cambia entre grupos la
# probabilidad de preferir la primera afirmación en personas con los mismos
# rasgos, en promedio sobre las personas de ambos grupos (`difference`, con signo;
# segundo grupo menos primero).
#
# `size` averages the change without its sign, so a loading that turns the
# comparison around at the two ends of the trait does not cancel out.
# ES: `size` promedia el cambio sin signo, para que no se anule una carga que
# cambia la comparación en sentidos opuestos en los dos extremos del rasgo.
# -----------------------------------------------------------------------------
.tl_dif_size <- function(first, second, input, impact) {
    n_traits <- length(input$traits)
    node <- .tl_normal_nodes(400, n_traits)
    # Persons of both groups, on the scale of the first one.
    # ES: Personas de ambos grupos, en la escala del primero.
    root <- function(group) chol(group$correlation)
    theta <- rbind(node %*% root(first), sweep(sweep(
        node %*% root(second), 2, impact$sd, `*`), 2, impact$difference, `+`))
    n <- length(input$statements)
    m <- nrow(input$pairs)
    chance <- function(group, sd, mean) {
        a <- group$value[seq_len(n)] / sd[input$trait]
        t <- group$value[group$kind == "threshold"]
        i <- input$pairs$first
        j <- input$pairs$second
        t <- t + a[i] * mean[input$trait[i]] - a[j] * mean[input$trait[j]]
        u <- group$unique
        vapply(seq_len(m), function(k) stats::pnorm(
            (-t[k] + a[i[k]] * theta[, input$trait[i[k]]] - a[j[k]] * theta[, input$trait[j[k]]]) /
                sqrt(u[i[k]] + u[j[k]])), numeric(nrow(theta)))
    }
    change <- chance(second, impact$sd, impact$difference) -
        chance(first, rep(1, n_traits), rep(0, n_traits))
    data.frame(block = input$pairs$block, first = input$statements[input$pairs$first],
               second = input$statements[input$pairs$second],
               difference = colMeans(change), size = colMeans(abs(change)),
               stringsAsFactors = FALSE)
}

# Evenly spread normal values, always the same (Halton sequence).
# ES: Valores normales repartidos por igual, siempre los mismos (secuencia de
# Halton).
.tl_normal_nodes <- function(n, dimensions) {
    primes <- 2
    while (length(primes) < dimensions) {
        next_one <- max(primes) + 1
        while (any(next_one %% primes == 0))
            next_one <- next_one + 1
        primes <- c(primes, next_one)
    }
    one <- function(base) vapply(seq_len(n), function(i) {
        value <- 0
        part <- 1 / base
        while (i > 0) {
            value <- value + part * (i %% base)
            i <- i %/% base
            part <- part / base
        }
        value
    }, numeric(1))
    stats::qnorm(vapply(primes[seq_len(dimensions)], one, numeric(n)))
}
