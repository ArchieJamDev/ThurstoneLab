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
# .tl_orthant()
#
# Probability that one, two or three standard normal variables with correlations
# `r` stay below the columns of `x`, with its first and second derivatives.
# The derivatives are exact; the trivariate probability is integrated with 40
# Gauss-Legendre `nodes` over the first variable.
# ES: Probabilidad de que una, dos o tres variables normales estándar con
# correlaciones `r` queden por debajo de las columnas de `x`, con sus primeras y
# segundas derivadas. Las derivadas son exactas; la probabilidad trivariada se
# integra con 40 `nodes` de Gauss-Legendre sobre la primera variable.
#
# Output: list(p, gradient (n x m), hessian (n x m x m)).
# -----------------------------------------------------------------------------
.tl_orthant <- function(x, r, nodes = 40) {
    n <- nrow(x)
    m <- ncol(x)
    phi2 <- function(a, b, rho)
        exp(-(a^2 - 2 * rho * a * b + b^2) / (2 * (1 - rho^2))) / (2 * pi * sqrt(1 - rho^2))
    # pbivnorm() returns NaN for infinite limits.
    # ES: pbivnorm() devuelve NaN con límites infinitos.
    below2 <- function(a, b, rho) {
        rho <- max(-1, min(1, rho))
        pbivnorm::pbivnorm(pmax(pmin(a, 38), -38), pmax(pmin(b, 38), -38), rep(rho, length(a)))
    }
    hessian <- array(0, c(n, m, m))
    if (m == 1) {
        density <- stats::dnorm(x[, 1])
        hessian[, 1, 1] <- -x[, 1] * density
        return(list(p = stats::pnorm(x[, 1]), gradient = matrix(density), hessian = hessian))
    }

    # Probability of the other variables given that variable i is at its limit.
    # ES: Probabilidad de las otras variables cuando la variable i está en su
    # límite.
    others <- function(i, z = x[, i], y = x) {
        rest <- setdiff(seq_len(m), i)
        sd <- sqrt(1 - r[i, rest]^2)
        limit <- lapply(seq_along(rest), function(k) (y[, rest[k]] - r[i, rest[k]] * z) / sd[k])
        if (m == 2)
            return(stats::pnorm(limit[[1]]))
        rho <- (r[rest[1], rest[2]] - r[i, rest[1]] * r[i, rest[2]]) / (sd[1] * sd[2])
        below2(limit[[1]], limit[[2]], rho)
    }
    gradient <- vapply(seq_len(m), function(i) stats::dnorm(x[, i]) * others(i), numeric(n))
    gradient <- matrix(gradient, n)
    for (i in seq_len(m - 1)) for (j in (i + 1):m) {
        value <- phi2(x[, i], x[, j], r[i, j])
        if (m == 3) {
            k <- setdiff(1:3, c(i, j))
            b <- solve(matrix(c(1, r[i, j], r[i, j], 1), 2), c(r[i, k], r[j, k]))
            spread <- sqrt(max(1 - sum(b * c(r[i, k], r[j, k])), 1e-12))
            value <- value * stats::pnorm((x[, k] - b[1] * x[, i] - b[2] * x[, j]) / spread)
        }
        hessian[, i, j] <- hessian[, j, i] <- value
    }
    for (i in seq_len(m))
        hessian[, i, i] <- -x[, i] * gradient[, i] -
            rowSums(matrix(hessian[, i, -i], n) * rep(r[i, -i], each = n))

    p <- if (m == 2) below2(x[, 1], x[, 2], r[1, 2]) else {
        rule <- .tl_gauss_legendre(nodes)
        upper <- pmin(x[, 1], 8)
        half <- (pmax(upper, -8) + 9) / 2
        # All the nodes at once, one column each.
        # ES: Todos los nodos a la vez, uno por columna.
        z <- as.vector(upper - outer(half, 1 - rule$node))
        total <- as.vector(matrix(stats::dnorm(z) * others(1, z), n) %*% rule$weight)
        total * half
    }
    list(p = p, gradient = gradient, hessian = hessian)
}

# Nodes and weights on (-1, 1), from the eigenvalues of the Jacobi matrix.
# ES: Nodos y pesos en (-1, 1), a partir de los autovalores de la matriz de
# Jacobi.
.tl_gauss_legendre <- function(n = 40) {
    i <- seq_len(n - 1)
    jacobi <- matrix(0, n, n)
    jacobi[cbind(i, i + 1)] <- jacobi[cbind(i + 1, i)] <- i / sqrt(4 * i^2 - 1)
    e <- eigen(jacobi, symmetric = TRUE)
    list(node = e$values, weight = 2 * e$vectors[1, ]^2)
}

# -----------------------------------------------------------------------------
# .tl_order_terms()
#
# One entry per block and answer given to it: the persons who gave it, and what
# its probability needs. The order a > b > c has the probability of two positive
# differences of utility, a - b and b - c, which correlate because b is in both.
# An answer that leaves comparisons unknown is the sum of the orders that it
# allows; when only the preferred statement is known, it is the probability that
# this statement beats each of the others.
# ES: Una entrada por bloque y respuesta dada: las personas que la dieron y lo
# que necesita su probabilidad. El orden a > b > c tiene la probabilidad de dos
# diferencias de utilidad positivas, a - b y b - c, que correlacionan porque b
# está en ambas. Una respuesta que deja comparaciones sin conocer es la suma de
# los órdenes que permite; si solo se conoce la afirmación preferida, es la
# probabilidad de que supere a cada una de las demás.
#
# Input: y - persons x comparisons (.tl_read_block(), the blocks side by side);
#   blocks - matrix of statement numbers; pars - list(loading, unique, trait: one
#   value per statement; threshold: one per comparison).
# -----------------------------------------------------------------------------
.tl_order_terms <- function(y, blocks, pars) {

    size <- ncol(blocks)
    n_traits <- max(pars$trait)
    pairs <- utils::combn(size, 2)
    all_orders <- .tl_orders(size)
    terms <- list()
    for (block in seq_len(nrow(blocks))) {
        at <- blocks[block, ]
        columns <- ncol(pairs) * (block - 1) + seq_len(ncol(pairs))
        tau <- matrix(0, size, size)
        # lavaan: the first statement is preferred when the difference of
        # utility is above the threshold, so its mean is minus the threshold.
        # ES: lavaan: se prefiere la primera afirmación si la diferencia de
        # utilidad supera el umbral, así que su media es menos el umbral.
        tau[t(pairs)] <- -pars$threshold[columns]
        tau <- tau - t(tau)

        # Differences of utility that have to be positive, one per row of `d`.
        # ES: Diferencias de utilidad que tienen que ser positivas, una por fila
        # de `d`.
        region <- function(d) {
            weight <- matrix(0, nrow(d), size)
            weight[cbind(seq_len(nrow(d)), d[, 1])] <- 1
            weight[cbind(seq_len(nrow(d)), d[, 2])] <- -1
            covariance <- weight %*% (pars$unique[at] * t(weight))
            sd <- sqrt(diag(covariance))
            slope <- matrix(0, nrow(d), n_traits)
            for (k in seq_len(size))
                slope[, pars$trait[at[k]]] <- slope[, pars$trait[at[k]]] +
                    weight[, k] * pars$loading[at[k]]
            list(mean = tau[d] / sd, slope = slope / sd, r = covariance / outer(sd, sd))
        }
        answer <- y[, columns, drop = FALSE]
        key <- apply(answer, 1, paste, collapse = " ")
        for (one in unique(key[rowSums(!is.na(answer)) > 0])) {
            persons <- which(key == one)
            pattern <- answer[persons[1], ]
            known <- !is.na(pattern)
            fits <- which(colSums(t(all_orders$y[, known, drop = FALSE]) != pattern[known]) == 0)
            first <- unique(all_orders$orders[fits, 1])
            regions <- if (length(first) == 1 && sum(known) == size - 1 && size > 2)
                list(region(cbind(first, setdiff(seq_len(size), first))))
            else lapply(fits, function(k) region(cbind(
                all_orders$orders[k, -size], all_orders$orders[k, -1])))
            terms[[length(terms) + 1]] <- list(persons = persons, regions = regions)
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
.tl_posterior <- function(theta, terms, prior_inverse, nodes = 40) {

    n <- nrow(theta)
    n_traits <- ncol(theta)
    value <- -0.5 * rowSums((theta %*% prior_inverse) * theta)
    gradient <- -theta %*% prior_inverse
    hessian <- aperm(array(-prior_inverse, c(n_traits, n_traits, n)), c(3, 1, 2))

    for (term in terms) {
        i <- term$persons
        p <- numeric(length(i))
        slope <- matrix(0, length(i), n_traits)
        curve <- array(0, c(length(i), n_traits, n_traits))
        for (region in term$regions) {
            b <- region$slope
            x <- sweep(theta[i, , drop = FALSE] %*% t(b), 2, region$mean, `+`)
            one <- .tl_orthant(x, region$r, nodes)
            p <- p + one$p
            slope <- slope + one$gradient %*% b
            second <- matrix(one$hessian, length(i)) %*% kronecker(b, b)
            curve <- curve + array(second, dim(curve))
        }
        # Bounded away from zero so that an extreme trial value cannot give an
        # infinite logarithm.
        # ES: Lejos de cero para que un valor de prueba extremo no dé un
        # logaritmo infinito.
        p <- pmax(p, 1e-300)
        slope <- slope / p
        value[i] <- value[i] + log(p)
        gradient[i, ] <- gradient[i, , drop = FALSE] + slope
        for (j in seq_len(n_traits)) for (k in seq_len(n_traits))
            hessian[i, j, k] <- hessian[i, j, k] - slope[, j] * slope[, k] + curve[, j, k] / p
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
# tolerance, nodes - how exact the scores are; the simulations need less.
# ES: checkpoint - función que se llama en cada iteración, para que jamovi pueda
#   detener el cálculo. tolerance, nodes - exactitud de las puntuaciones; las
#   simulaciones necesitan menos.
# -----------------------------------------------------------------------------
.tl_scores <- function(y, blocks, pars, correlation, checkpoint = function() NULL,
                       max_iter = 50, tolerance = 1e-8, nodes = 40) {

    n <- nrow(y)
    n_traits <- ncol(correlation)
    terms <- .tl_order_terms(y, blocks, pars)
    prior_inverse <- solve(correlation)
    theta <- matrix(0, n, n_traits)
    now <- .tl_posterior(theta, terms, prior_inverse, nodes)
    done <- rep(FALSE, n)
    # Rounding error of the probabilities, larger with fewer nodes.
    # ES: Error de redondeo de las probabilidades, mayor con menos nodos.
    slack <- max(1e-10, tolerance^2)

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
            trial <- .tl_posterior(theta + step, terms, prior_inverse, nodes)
            worse <- !(trial$value >= now$value - slack)
            if (!any(worse))
                break
            step[worse, ] <- step[worse, ] / 2
        }
        step[worse, ] <- 0
        theta <- theta + step
        now <- if (any(worse)) .tl_posterior(theta, terms, prior_inverse, nodes) else trial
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
    failed <- apply(abs(now$gradient), 1, max) > max(1e-5, tolerance) | rowSums(!is.finite(se)) > 0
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
