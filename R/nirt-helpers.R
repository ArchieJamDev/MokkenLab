# -----------------------------------------------------------------------------
# MokkenLab
# A jamovi module for Mokken scale analysis and evidence-based methodological
# decision support on nonparametric item response theory.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of MokkenLab.
#
# MokkenLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# MokkenLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with MokkenLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Nonparametric computations that mokken does not offer.
# ES: Cálculos no paramétricos que mokken no ofrece.
#
# - Scalability of an item with respect to a set of items, and between two
#   sets (the same covariance ratio that defines Hij and Hi; Mokken, 1971;
#   Sijtsma & Molenaar, 2002).
# - Confirmatory DETECT for a partition of the items (Zhang & Stout, 1999).
# - Adjusted Rand index between two partitions (Hubert & Arabie, 1985).
# - Nonparametric person-fit statistics: normed Guttman errors, U3 and Ht
#   (Meijer & Sijtsma, 2001; Emons, 2008; Sijtsma, 1986), with fences from
#   the adjusted boxplot (Hubert & Vandervieren, 2008).
#
# Every function is plain R with no package beyond stats, and each one is
# checked against mokken (Hi, G+) or against its definition in
# tests/testthat/test-nirt-helpers.R.
#
# ES: Cada función es R simple sin paquetes además de stats, y se comprueba
# contra mokken (Hi, G+) o contra su definición en
# tests/testthat/test-nirt-helpers.R.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .mk_cov_parts()
#
# Input: X - numeric matrix of item scores (complete).
# Output: list(S, Smax): the item covariance matrix and the maximum
#   covariance each pair could reach given its marginal distributions (the
#   covariance of the sorted columns). Hij = S / Smax; Hi and H are ratios of
#   sums of these (Mokken, 1971; Molenaar, 1991).
# ES: Salida: la matriz de covarianzas de los ítems y la covarianza máxima que
#   cada par podría alcanzar dadas sus distribuciones marginales (la
#   covarianza de las columnas ordenadas).
# -----------------------------------------------------------------------------
.mk_cov_parts <- function(X) {
    X <- as.matrix(X)
    S <- stats::cov(X)
    Smax <- stats::cov(apply(X, 2, sort))
    list(S = S, Smax = Smax)
}

# -----------------------------------------------------------------------------
# .mk_hi_by_set()
#
# Input: X - item matrix; membership - character vector (one label per
#   column of X) giving the set of each item.
# Output: matrix items x sets with the scalability of each item with respect
#   to the items of each set (the item itself left out). With every other
#   item as the set, this is mokken's Hi.
# ES: Salida: matriz ítems x conjuntos con la escalabilidad de cada ítem
#   respecto de los ítems de cada conjunto (sin el propio ítem). Con todos
#   los demás ítems como conjunto, es el Hi de mokken.
# -----------------------------------------------------------------------------
.mk_hi_by_set <- function(X, membership) {
    parts <- .mk_cov_parts(X)
    S <- parts$S
    Smax <- parts$Smax
    diag(S) <- 0
    diag(Smax) <- 0
    sets <- unique(membership)
    out <- matrix(NA_real_, ncol(S), length(sets), dimnames = list(colnames(X), sets))
    for (k in seq_along(sets)) {
        cols <- which(membership == sets[k])
        num <- rowSums(S[, cols, drop = FALSE])
        den <- rowSums(Smax[, cols, drop = FALSE])
        out[, k] <- ifelse(den > 0, num / den, NA_real_)
        # An item alone in its set has no partner there.
        # ES: Un ítem solo en su conjunto no tiene pareja allí.
        if (length(cols) == 1)
            out[cols, k] <- NA_real_
    }
    out
}

# -----------------------------------------------------------------------------
# .mk_h_between_sets()
#
# Input: X, membership as above.
# Output: square matrix sets x sets. Off the diagonal: the scalability of the
#   item pairs formed by one item of each set (sum of their covariances over
#   the sum of their maximum covariances). On the diagonal: H of the set.
# ES: Salida: matriz cuadrada conjuntos x conjuntos. Fuera de la diagonal:
#   la escalabilidad de los pares formados por un ítem de cada conjunto. En la
#   diagonal: H del conjunto.
# -----------------------------------------------------------------------------
.mk_h_between_sets <- function(X, membership) {
    parts <- .mk_cov_parts(X)
    S <- parts$S
    Smax <- parts$Smax
    sets <- unique(membership)
    out <- matrix(NA_real_, length(sets), length(sets), dimnames = list(sets, sets))
    for (a in seq_along(sets)) for (b in seq_along(sets)) {
        ia <- which(membership == sets[a])
        ib <- which(membership == sets[b])
        if (a == b) {
            if (length(ia) < 2) next
            s <- S[ia, ia]
            m <- Smax[ia, ia]
            num <- sum(s[upper.tri(s)])
            den <- sum(m[upper.tri(m)])
        } else {
            num <- sum(S[ia, ib])
            den <- sum(Smax[ia, ib])
        }
        out[a, b] <- if (den > 0) num / den else NA_real_
    }
    out
}

# -----------------------------------------------------------------------------
# .mk_detect()
#
# Input: X - item matrix (complete); membership - set of each item.
# Output: list(detect, assi, ratio, pairs, ccov): confirmatory DETECT for
#   the partition. Each conditional covariance is the estimator of Zhang and
#   Stout (1999): the average of the covariance conditional on the rest score
#   (total without the two items) and on the total score, each averaged over
#   score groups weighted by their size. DETECT = 100 times the mean of delta_ij * ccov_ij over the
#   item pairs, with delta = +1 for pairs in the same set and -1 otherwise;
#   ASSI is the mean of delta_ij * sign(ccov_ij); RATIO = DETECT over the
#   mean of |ccov_ij| (times 100). conditioning = "total" conditions on the
#   total score only, which reproduces sirt::conf.detect(use_sum_score =
#   TRUE, bias_corr = FALSE) and is used only to validate this function.
# ES: Salida: DETECT confirmatorio para la partición. Cada covarianza
#   condicional es el estimador de Zhang y Stout (1999): el promedio de la
#   covarianza condicionada a la puntuación resto y a la total, cada una
#   promediada sobre grupos de puntuación ponderados por su tamaño.
# -----------------------------------------------------------------------------
.mk_detect <- function(X, membership, checkpoint = function() NULL, conditioning = "both") {
    .mk_detect_score(.mk_ccov(X, checkpoint, conditioning), membership)
}

# -----------------------------------------------------------------------------
# .mk_ccov()
#
# Input: X - item matrix (complete); checkpoint - called once per item, so
#   jamovi can interrupt; conditioning - as in .mk_detect().
# Output: J x J matrix of conditional covariances. It depends only on the
#   item scores, not on the partition, so it is computed once per data set
#   and cached; .mk_detect_score() scores any partition against it.
# ES: Salida: matriz J x J de covarianzas condicionales. Depende solo de las
#   puntuaciones, no de la partición: se calcula una vez y se guarda en
#   caché; .mk_detect_score() evalúa cualquier partición con ella.
# -----------------------------------------------------------------------------
.mk_ccov <- function(X, checkpoint = function() NULL, conditioning = "both") {
    X <- as.matrix(X)
    J <- ncol(X)
    total <- rowSums(X)
    # Covariance within each score group with denominator n (maximum
    # likelihood), weighted by the group's share of the sample; a group of
    # one case has covariance 0. Same definition as sirt::ccov.np() with
    # use_sum_score = TRUE.
    # ES: Covarianza dentro de cada grupo de puntuación con denominador n,
    # ponderada por la proporción del grupo; un grupo de un caso tiene
    # covarianza 0. La misma definición que sirt::ccov.np().
    cond_cov <- function(x, y, s) {
        mx <- stats::ave(x, s)
        my <- stats::ave(y, s)
        sum((x - mx) * (y - my)) / length(s)
    }
    ccov <- matrix(NA_real_, J, J, dimnames = list(colnames(X), colnames(X)))
    for (i in seq_len(J - 1)) {
        checkpoint()
        for (j in (i + 1):J) {
            rest <- total - X[, i] - X[, j]
            v <- if (identical(conditioning, "total")) cond_cov(X[, i], X[, j], total)
                 else mean(c(cond_cov(X[, i], X[, j], rest), cond_cov(X[, i], X[, j], total)))
            ccov[i, j] <- ccov[j, i] <- v
        }
    }
    ccov
}

# -----------------------------------------------------------------------------
# .mk_detect_score()
#
# Input: ccov - matrix from .mk_ccov(); membership - set of each item.
# Output: list(detect, assi, ratio, pairs, ccov), as .mk_detect().
# ES: Salida: DETECT, ASSI y RATIO de la partición con esa matriz.
# -----------------------------------------------------------------------------
.mk_detect_score <- function(ccov, membership) {
    up <- upper.tri(ccov)
    delta <- outer(membership, membership, function(a, b) ifelse(a == b, 1, -1))
    c_up <- ccov[up]
    d_up <- delta[up]
    ok <- is.finite(c_up)
    if (!any(ok))
        return(list(detect = NA_real_, assi = NA_real_, ratio = NA_real_, pairs = 0L, ccov = ccov))
    detect <- 100 * mean(d_up[ok] * c_up[ok])
    absolute <- 100 * mean(abs(c_up[ok]))
    list(detect = detect,
         assi = mean(d_up[ok] * sign(c_up[ok])),
         ratio = if (absolute > 0) detect / absolute else NA_real_,
         pairs = sum(ok), ccov = ccov)
}

# -----------------------------------------------------------------------------
# .mk_adjusted_rand()
#
# Input: a, b - two partitions of the same items (labels).
# Output: the adjusted Rand index (Hubert & Arabie, 1985): 1 for identical
#   partitions, about 0 for agreement expected by chance.
# ES: Salida: el índice de Rand ajustado: 1 para particiones idénticas,
#   cerca de 0 para el acuerdo esperado por azar.
# -----------------------------------------------------------------------------
.mk_adjusted_rand <- function(a, b) {
    tab <- table(as.character(a), as.character(b))
    n <- sum(tab)
    if (n < 2)
        return(NA_real_)
    comb2 <- function(x) x * (x - 1) / 2
    index <- sum(comb2(tab))
    sum_a <- sum(comb2(rowSums(tab)))
    sum_b <- sum(comb2(colSums(tab)))
    expected <- sum_a * sum_b / comb2(n)
    maximum <- (sum_a + sum_b) / 2
    if (maximum == expected)
        return(if (index == expected) 1 else NA_real_)
    (index - expected) / (maximum - expected)
}

# -----------------------------------------------------------------------------
# .mk_item_steps()
#
# Input: X - item matrix with scores starting at `lowest`.
# Output: list(passed, step_item, step_level, p): passed is an N x steps
#   0/1 matrix (step h of item i is passed when X_i >= lowest + h); p is the
#   popularity of each step (the proportion who passed it). Steps never or
#   always passed are kept: they carry no information for a respondent but
#   keep the number of steps equal to the maximum score.
# ES: Salida: matriz N x pasos de 0/1 (el paso h del ítem i se supera cuando
#   X_i >= mínimo + h) y la popularidad de cada paso.
# -----------------------------------------------------------------------------
.mk_item_steps <- function(X, lowest) {
    X <- as.matrix(X) - lowest
    m <- max(X)
    step_item <- rep(seq_len(ncol(X)), each = m)
    step_level <- rep(seq_len(m), times = ncol(X))
    passed <- matrix(0L, nrow(X), length(step_item))
    for (s in seq_along(step_item))
        passed[, s] <- as.integer(X[, step_item[s]] >= step_level[s])
    list(passed = passed, step_item = step_item, step_level = step_level,
         p = colMeans(passed), m = m, scores = rowSums(X))
}

# -----------------------------------------------------------------------------
# .mk_best_by_score()
#
# Input: value - list (one element per item) of the values of its steps in
#   order h = 1..m; maximize - TRUE for the maximum, FALSE for the minimum.
# Output: vector over scores r = 0..sum(m) with the largest (smallest) sum of
#   step values a response pattern with score r can reach, given that the
#   steps of an item are passed in order (dynamic programming over items).
# ES: Salida: vector sobre puntuaciones r = 0..sum(m) con la mayor (menor)
#   suma de valores de pasos que alcanza un patrón con puntuación r, dado que
#   los pasos de un ítem se superan en orden.
# -----------------------------------------------------------------------------
.mk_best_by_score <- function(value, maximize = TRUE) {
    worst <- if (maximize) -Inf else Inf
    pick <- if (maximize) max else min
    best <- 0
    for (v in value) {
        prefix <- c(0, cumsum(v))
        new <- rep(worst, length(best) + length(v))
        for (r in seq_along(best) - 1)
            for (a in seq_along(prefix) - 1)
                new[r + a + 1] <- pick(new[r + a + 1], best[r + 1] + prefix[a + 1])
        best <- new
    }
    best
}

# -----------------------------------------------------------------------------
# .mk_person_fit()
#
# Input: X - item matrix (complete); lowest - lowest possible score.
# Output: data frame, one row per respondent, with
#   G       Guttman errors over the item steps ordered by popularity; tied
#           steps count half an error, the expected value of mokken's random
#           tie-breaking (equals mokken's G+ when no step is tied).
#   Gnormed G over its maximum for the respondent's total score (Meijer,
#           1994; Emons, 2008), from 0 (Guttman pattern) to 1.
#   U3      van der Flier's U3, for item steps (Emons, 2008): 0 for the
#           Guttman pattern, 1 for its reverse. Step log-odds use
#           popularities kept within [0.5/N, 1 - 0.5/N].
#   Ht      Sijtsma's (1986) person scalability, dichotomous items only:
#           the respondent's covariance with every other respondent over the
#           items, relative to its maximum; low values indicate misfit.
#   Statistics are NA for the lowest and highest total scores, where every
#   pattern is a Guttman pattern.
# ES: Salida: un renglón por persona con G, Gnormed, U3 y Ht (solo ítems
#   dicotómicos). Valen NA en las puntuaciones mínima y máxima, donde todo
#   patrón es de Guttman.
# -----------------------------------------------------------------------------
.mk_person_fit <- function(X, lowest) {
    X <- as.matrix(X)
    N <- nrow(X)
    st <- .mk_item_steps(X, lowest)
    R <- length(st$p)
    r <- rowSums(st$passed)
    rank_step <- rank(-st$p, ties.method = "average")

    # Guttman errors and their maximum for each score.
    # ES: Errores de Guttman y su máximo para cada puntuación.
    G <- as.numeric(st$passed %*% (rank_step - 1)) - r * (r - 1) / 2
    by_item <- function(v) lapply(seq_len(ncol(X)), function(i) v[st$step_item == i])
    gmax <- .mk_best_by_score(by_item(rank_step - 1), TRUE) - (0:R) * ((0:R) - 1) / 2
    Gnormed <- ifelse(r > 0 & r < R & gmax[r + 1] > 0, G / gmax[r + 1], NA_real_)

    # U3 for item steps.
    # ES: U3 para pasos de ítem.
    p <- pmin(pmax(st$p, 0.5 / N), 1 - 0.5 / N)
    logit <- log(p / (1 - p))
    W <- as.numeric(st$passed %*% logit)
    wmax <- .mk_best_by_score(by_item(logit), TRUE)
    wmin <- .mk_best_by_score(by_item(logit), FALSE)
    span <- wmax[r + 1] - wmin[r + 1]
    U3 <- ifelse(r > 0 & r < R & span > 0, (wmax[r + 1] - W) / span, NA_real_)

    # Ht, dichotomous items only (.mk_two_valued()): each item is scored 1
    # at its higher observed value, so 1/2 or 0/2 coding gives the same Ht
    # as 0/1.
    # ES: Ht, solo ítems dicotómicos (.mk_two_valued()): cada ítem vale 1 en
    # su valor observado más alto, así que 1/2 o 0/2 dan el mismo Ht que 0/1.
    Ht <- rep(NA_real_, N)
    if (.mk_two_valued(X)) {
        J <- ncol(X)
        Y <- vapply(seq_len(J), function(j) {
            top <- max(X[, j])
            as.numeric(X[, j] == top & top > lowest)
        }, numeric(N))
        Y <- matrix(Y, nrow = N)
        t <- rowSums(Y) / J
        col_sums <- colSums(Y)
        # Sum over the other respondents of t_nm (proportion of items both
        # passed) and of min(t_n, t_m), each in O(N J).
        # ES: Suma sobre las demás personas de t_nm y de min(t_n, t_m).
        sum_tnm <- as.numeric(Y %*% col_sums - rowSums(Y)) / J
        sum_t <- sum(t) - t
        o <- sort(t)
        below <- findInterval(t, o, left.open = TRUE)
        cum <- c(0, cumsum(o))
        sum_min <- cum[below + 1] + t * (N - below) - t
        num <- sum_tnm - t * sum_t
        den <- sum_min - t * sum_t
        Ht <- ifelse(t > 0 & t < 1 & den > 0, num / den, NA_real_)
    }
    data.frame(G = G, Gnormed = Gnormed, U3 = U3, Ht = Ht)
}

# -----------------------------------------------------------------------------
# .mk_two_valued()
#
# Input: X - item matrix (complete). Output: TRUE when every item takes at
#   most two observed values, the one definition of "dichotomous" used for Ht
#   by .mk_person_fit() and by the Mokken Scale Analysis report.
# ES: Salida: TRUE cuando cada ítem toma como mucho dos valores observados,
#   la única definición de "dicotómico" usada para Ht.
# -----------------------------------------------------------------------------
.mk_two_valued <- function(X) {
    X <- as.matrix(X)
    ncol(X) > 0 && all(vapply(seq_len(ncol(X)), function(j) length(unique(X[, j])) <= 2, logical(1)))
}

# -----------------------------------------------------------------------------
# .mk_medcouple()
#
# Input: x - numeric vector. Output: the medcouple, a robust measure of
#   skewness (Brys et al., 2004), computed exactly; above 4000 values it is
#   computed on 4000 evenly spaced order statistics, which keeps memory
#   bounded and changes it only in the third decimal.
# ES: Salida: el medcouple, medida robusta de asimetría; con más de 4000
#   valores se calcula sobre 4000 estadísticos de orden equiespaciados.
# -----------------------------------------------------------------------------
.mk_medcouple <- function(x) {
    x <- sort(x[is.finite(x)])
    if (length(x) < 3)
        return(0)
    if (length(x) > 4000)
        x <- x[round(seq(1, length(x), length.out = 4000))]
    med <- stats::median(x)
    xp <- x[x >= med]
    xn <- x[x <= med]
    h <- outer(xn, xp, function(a, b) ((b - med) - (med - a)) / (b - a))
    tie <- outer(xn, xp, "==")
    if (any(tie)) {
        rn <- seq_along(xn)
        rp <- seq_along(xp)
        # Pairs tied at the median get -1, 0 or +1 in a balanced pattern
        # (zero on the anti-diagonal of the tied block), as in Brys et al.
        # (2004), written for ascending, one-based xn and xp.
        # ES: Los pares empatados en la mediana reciben -1, 0 o +1 en un
        # patrón equilibrado (cero en la antidiagonal del bloque empatado).
        h[tie] <- sign(outer(rn, rp, function(i, j) i + j - 1 - length(xn)))[tie]
    }
    stats::median(h)
}

# -----------------------------------------------------------------------------
# .mk_fences()
#
# Input: x - numeric vector.
# Output: list(lower1, upper1, lower2, upper2): Tukey's fences (quartile
#   -/+ 1.5 IQR) and the fences of the adjusted boxplot for skewed data
#   (Hubert & Vandervieren, 2008).
# ES: Salida: las vallas de Tukey y las del diagrama de caja ajustado para
#   datos asimétricos (Hubert y Vandervieren, 2008).
# -----------------------------------------------------------------------------
.mk_fences <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 4)
        return(list(lower1 = NA_real_, upper1 = NA_real_, lower2 = NA_real_, upper2 = NA_real_))
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
    iqr <- q[2] - q[1]
    mc <- .mk_medcouple(x)
    if (mc >= 0) {
        lo <- exp(-4 * mc)
        hi <- exp(3 * mc)
    } else {
        lo <- exp(-3 * mc)
        hi <- exp(4 * mc)
    }
    list(lower1 = q[1] - 1.5 * iqr, upper1 = q[2] + 1.5 * iqr,
         lower2 = q[1] - 1.5 * lo * iqr, upper2 = q[2] + 1.5 * hi * iqr)
}
