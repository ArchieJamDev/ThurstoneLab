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
# Scores of the persons under the Thurstonian IRT model.
# ES: Puntuaciones de las personas en el modelo IRT thurstoniano.
#
# The likelihood of a person is the probability of the whole order given in
# each block (genuine likelihood; Yousfi, 2020), not the product of the
# comparisons as if they were independent, which would make the scores look more
# precise than they are. The score is the mode of the posterior distribution
# (MAP) with a normal prior: mean 0 and the estimated trait correlations.
# ES: La verosimilitud de una persona es la probabilidad del orden completo que
# dio en cada bloque (verosimilitud genuina; Yousfi, 2020), no el producto de
# las comparaciones como si fueran independientes, que haría parecer las
# puntuaciones más precisas de lo que son. La puntuación es la moda de la
# distribución posterior (MAP) con una previa normal: media 0 y las
# correlaciones estimadas entre rasgos.
#
# The module has its own code because ThurMod::get.scores() 1.1.20 differs from
# the estimated model in two points: it reads the thresholds with the opposite
# sign to lavaan's, and it takes the unique variance of a comparison for that of
# a statement. With both corrected, its scores equal these ones
# (validation/scores_equivalence.R).
# ES: El módulo tiene código propio porque ThurMod::get.scores() 1.1.20 se
# aparta del modelo estimado en dos puntos: lee los umbrales con el signo
# contrario al de lavaan y toma la varianza única de una comparación como la de
# una afirmación. Con ambos corregidos, sus puntuaciones son iguales a estas
# (validation/scores_equivalence.R).
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .tl_order_terms()
#
# One entry per block and order of preference (six per block): the persons who
# gave it, and what its probability needs. When statement a is preferred to b
# and b to c, the probability is that of two positive differences of utility,
# a bivariate normal whose correlation comes from b being in both.
# ES: Una entrada por bloque y orden de preferencia (seis por bloque): las
# personas que lo dieron y lo que necesita su probabilidad. Si se prefiere a
# sobre b y b sobre c, es la probabilidad de dos diferencias de utilidad
# positivas: una normal bivariada cuya correlación viene de que b está en ambas.
#
# Input: ranks - matrix of persons x statements, three columns per block, 1 =
#   most preferred; pars - list(loading, unique, trait: one value per
#   statement; threshold: one per comparison, 1-2, 1-3 and 2-3 of each block).
# -----------------------------------------------------------------------------
.tl_order_terms <- function(ranks, pars) {

    n_traits <- max(pars$trait)
    orders <- rbind(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))
    terms <- list()
    for (block in seq_len(ncol(ranks) / 3)) {
        at <- 3 * (block - 1) + 1:3
        tau <- matrix(0, 3, 3)
        # lavaan: the first statement is preferred when the difference of
        # utility is above the threshold, so its mean is minus the threshold.
        # ES: lavaan: se prefiere la primera afirmación si la diferencia de
        # utilidad supera el umbral, así que su media es menos el umbral.
        tau[cbind(c(1, 1, 2), c(2, 3, 3))] <- -pars$threshold[at]
        tau <- tau - t(tau)

        difference <- function(i, j) {
            slope <- numeric(n_traits)
            slope[pars$trait[at[i]]] <- pars$loading[at[i]]
            slope[pars$trait[at[j]]] <- slope[pars$trait[at[j]]] - pars$loading[at[j]]
            sd <- sqrt(pars$unique[at[i]] + pars$unique[at[j]])
            list(mean = tau[i, j] / sd, slope = slope / sd, sd = sd)
        }
        for (k in 1:6) {
            o <- orders[k, ]
            persons <- which(ranks[, at[o[1]]] < ranks[, at[o[2]]] &
                                 ranks[, at[o[2]]] < ranks[, at[o[3]]])
            if (length(persons) == 0)
                next
            first <- difference(o[1], o[2])
            second <- difference(o[2], o[3])
            terms[[length(terms) + 1]] <- list(
                persons = persons, first = first, second = second,
                r = -pars$unique[at[o[2]]] / (first$sd * second$sd))
        }
    }
    terms
}

# -----------------------------------------------------------------------------
# .tl_posterior()
#
# Log posterior of every person at `theta` (persons x traits), with its
# gradient and matrix of second derivatives, both exact.
# ES: Logaritmo de la posterior de cada persona en `theta` (personas x rasgos),
# con su gradiente y su matriz de segundas derivadas, ambos exactos.
# -----------------------------------------------------------------------------
.tl_posterior <- function(theta, terms, prior_inverse) {

    n <- nrow(theta)
    n_traits <- ncol(theta)
    value <- -0.5 * rowSums((theta %*% prior_inverse) * theta)
    gradient <- -theta %*% prior_inverse
    hessian <- aperm(array(-prior_inverse, c(n_traits, n_traits, n)), c(3, 1, 2))

    for (term in terms) {
        i <- term$persons
        r <- term$r
        a <- term$first$slope
        b <- term$second$slope
        x <- term$first$mean + as.vector(theta[i, , drop = FALSE] %*% a)
        y <- term$second$mean + as.vector(theta[i, , drop = FALSE] %*% b)
        root <- sqrt(1 - r^2)
        # Bounded away from zero so that an extreme trial value cannot give an
        # infinite logarithm.
        # ES: Lejos de cero para que un valor de prueba extremo no dé un
        # logaritmo infinito.
        p <- pmax(pbivnorm::pbivnorm(x, y, rep(r, length(x))), 1e-300)
        density <- exp(-(x^2 - 2 * r * x * y + y^2) / (2 * root^2)) / (2 * pi * root)
        px <- stats::dnorm(x) * stats::pnorm((y - r * x) / root)
        py <- stats::dnorm(y) * stats::pnorm((x - r * y) / root)
        pxx <- -x * px - r * density
        pyy <- -y * py - r * density

        value[i] <- value[i] + log(p)
        slope <- outer(px / p, a) + outer(py / p, b)
        gradient[i, ] <- gradient[i, , drop = FALSE] + slope
        for (j in seq_len(n_traits)) for (k in seq_len(n_traits))
            hessian[i, j, k] <- hessian[i, j, k] - slope[, j] * slope[, k] +
                (pxx * a[j] * a[k] + density * (a[j] * b[k] + b[j] * a[k]) +
                     pyy * b[j] * b[k]) / p
    }
    list(value = value, gradient = gradient, hessian = hessian)
}

# -----------------------------------------------------------------------------
# .tl_scores()
#
# MAP scores and standard errors. The log posterior is concave (the probability
# of an order is log-concave in the traits), so Newton's method reaches its
# only maximum; a step that does not improve a person is halved for that
# person.
# ES: Puntuaciones MAP y errores estándar. El logaritmo de la posterior es
# cóncavo (la probabilidad de un orden es log-cóncava en los rasgos), así que el
# método de Newton llega a su único máximo; un paso que no mejora a una persona
# se reduce a la mitad para ella.
#
# Output: list(score, se), persons x traits. Persons without a converged
#   solution are NA in both.
# ES: Salida: list(score, se), personas x rasgos. Las personas sin solución
#   convergida quedan en NA en ambas.
#
# checkpoint - function called at each iteration, so jamovi can stop the run.
# ES: checkpoint - función que se llama en cada iteración, para que jamovi pueda
#   detener el cálculo.
# -----------------------------------------------------------------------------
.tl_scores <- function(ranks, pars, correlation, checkpoint = function() NULL,
                       max_iter = 50, tolerance = 1e-8) {

    n <- nrow(ranks)
    n_traits <- ncol(correlation)
    terms <- .tl_order_terms(ranks, pars)
    prior_inverse <- solve(correlation)
    theta <- matrix(0, n, n_traits)
    now <- .tl_posterior(theta, terms, prior_inverse)
    done <- rep(FALSE, n)

    solve_each <- function(posterior, persons)
        t(vapply(persons, function(i) tryCatch(
            solve(-posterior$hessian[i, , ], posterior$gradient[i, ]),
            error = function(e) rep(NA_real_, n_traits)), numeric(n_traits)))

    for (iteration in seq_len(max_iter)) {
        checkpoint()
        step <- matrix(0, n, n_traits)
        step[!done, ] <- matrix(solve_each(now, which(!done)), ncol = n_traits)
        step[!is.finite(step)] <- 0
        for (halving in 0:20) {
            trial <- .tl_posterior(theta + step, terms, prior_inverse)
            worse <- !(trial$value >= now$value - 1e-10)
            if (!any(worse))
                break
            step[worse, ] <- step[worse, ] / 2
        }
        step[worse, ] <- 0
        theta <- theta + step
        now <- if (any(worse)) .tl_posterior(theta, terms, prior_inverse) else trial
        done <- apply(abs(now$gradient), 1, max) < tolerance
        if (all(done))
            break
    }

    se <- t(vapply(seq_len(n), function(i) tryCatch(
        sqrt(diag(solve(matrix(-now$hessian[i, , ], n_traits)))),
        error = function(e) rep(NA_real_, n_traits)), numeric(n_traits)))
    se <- matrix(se, ncol = n_traits)
    # A gradient this small leaves the score exact to more than four decimals.
    # ES: Un gradiente así de pequeño deja la puntuación exacta a más de cuatro
    # decimales.
    failed <- apply(abs(now$gradient), 1, max) > 1e-5 | rowSums(!is.finite(se)) > 0
    theta[failed, ] <- NA
    se[failed, ] <- NA
    list(score = theta, se = se)
}

# -----------------------------------------------------------------------------
# .tl_reliability()
#
# Empirical reliability of each trait: variance of the scores over that variance
# plus the mean squared standard error. This is the form for scores that use a
# prior: their variance already lacks the error part, so subtracting it again
# would count it twice.
# ES: Fiabilidad empírica de cada rasgo: varianza de las puntuaciones entre esa
# varianza más la media del error estándar al cuadrado. Es la forma para
# puntuaciones con distribución previa: a su varianza ya le falta la parte de
# error, y restarla de nuevo la contaría dos veces.
# -----------------------------------------------------------------------------
.tl_reliability <- function(scores) {
    variance <- apply(scores$score, 2, stats::var, na.rm = TRUE)
    variance / (variance + colMeans(scores$se^2, na.rm = TRUE))
}
