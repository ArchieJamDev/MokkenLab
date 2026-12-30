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
# Tests of the computations MokkenLab does itself (R/nirt-helpers.R): each
# one against mokken, sirt or its definition.
# ES: Pruebas de los cálculos que hace MokkenLab (R/nirt-helpers.R): cada uno
# contra mokken, sirt o su definición.
# -----------------------------------------------------------------------------

test_that("Hi with every other item equals mokken's Hi", {
    X <- as.matrix(edgeScaleData())
    h <- mokken::coefH(X, se = FALSE, nice.output = FALSE, results = FALSE)
    by_set <- MokkenLab:::.mk_hi_by_set(X, rep("all", ncol(X)))
    expect_equal(as.numeric(by_set[, 1]), as.numeric(h$Hi), tolerance = 1e-10)
})

test_that("H of a set on the diagonal equals mokken's H of its items", {
    X <- as.matrix(edgeTwoDimData())
    m <- rep(c("a", "b"), length.out = ncol(X))
    between <- MokkenLab:::.mk_h_between_sets(X, m)
    ha <- mokken::coefH(X[, m == "a"], se = FALSE, nice.output = FALSE, results = FALSE)$H
    expect_equal(between["a", "a"], as.numeric(ha), tolerance = 1e-10)
    expect_true(between["a", "b"] < between["a", "a"])
})

test_that("Guttman errors equal mokken's G+ when no item step is tied", {
    data("transreas", package = "mokken", envir = environment())
    X <- as.matrix(transreas[, -1])
    steps <- MokkenLab:::.mk_item_steps(X, 0)
    expect_equal(anyDuplicated(steps$p), 0L)
    pf <- MokkenLab:::.mk_person_fit(X, 0)
    expect_equal(pf$G, as.numeric(mokken::check.errors(X)$Gplus))
})

test_that("Gnormed, U3 and Ht follow their definitions for dichotomous items", {
    withr::local_seed(7)
    theta <- stats::rnorm(200)
    X <- sapply(seq(-1.5, 1.5, length.out = 8), function(b) as.integer(stats::runif(200) < stats::plogis(2 * (theta - b))))
    pf <- MokkenLab:::.mk_person_fit(X, 0)
    J <- ncol(X); N <- nrow(X); r <- rowSums(X)
    p <- pmin(pmax(colMeans(X), 0.5 / N), 1 - 0.5 / N)
    o <- order(-p); l <- log(p / (1 - p)); ls <- l[o]
    t <- r / J
    for (n in which(r > 0 & r < J)[1:25]) {
        x <- X[n, o]
        g <- sum(sapply(seq_len(J), function(j) x[j] * sum(1 - x[seq_len(j - 1)])))
        expect_equal(pf$Gnormed[n], g / (r[n] * (J - r[n])))
        u3 <- (sum(ls[1:r[n]]) - sum(X[n, ] * l)) / (sum(ls[1:r[n]]) - sum(ls[(J - r[n] + 1):J]))
        expect_equal(pf$U3[n], u3)
        others <- setdiff(seq_len(N), n)
        tnm <- as.numeric(X[others, ] %*% X[n, ]) / J
        ht <- sum(tnm - t[n] * t[others]) / sum(pmin(t[n], t[others]) - t[n] * t[others])
        expect_equal(pf$Ht[n], ht)
    }
    expect_true(all(is.na(pf$Gnormed[r == 0 | r == J])))
})

test_that("person fit flags a reversed response pattern", {
    X <- as.matrix(edgeScaleData())
    X[1, ] <- 4 - X[which.max(rowSums(X) == 16), ]
    good <- X[which(rowSums(X) == sum(X[1, ]))[2], ]
    pf <- MokkenLab:::.mk_person_fit(X, 0)
    expect_true(pf$U3[1] > stats::quantile(pf$U3, 0.9, na.rm = TRUE))
    expect_true(pf$Gnormed[1] > stats::quantile(pf$Gnormed, 0.9, na.rm = TRUE))
})

test_that("confirmatory DETECT conditioned on the total score reproduces sirt", {
    skip_if_not_installed("sirt")
    X <- as.matrix(edgeTwoDimData())
    m <- rep(c("a", "b"), length.out = ncol(X))
    ours <- MokkenLab:::.mk_detect(X, m, conditioning = "total")
    capture.output(ref <- sirt::conf.detect(X, score = rowSums(X), itemcluster = m, progress = FALSE,
                                            use_sum_score = TRUE, bias_corr = FALSE))
    expect_equal(ours$detect, ref$detect["DETECT", "unweighted"], tolerance = 1e-8)
    expect_equal(ours$assi, ref$detect["ASSI", "unweighted"], tolerance = 1e-8)
    expect_equal(ours$ratio, ref$detect["RATIO", "unweighted"], tolerance = 1e-8)
})

test_that("DETECT is larger for the true partition of two-dimensional data", {
    X <- as.matrix(edgeTwoDimData())
    true <- rep(c("a", "b"), length.out = ncol(X))
    wrong <- rep(c("a", "b"), each = ncol(X) / 2)
    expect_gt(MokkenLab:::.mk_detect(X, true)$detect, MokkenLab:::.mk_detect(X, wrong)$detect)
    expect_gt(MokkenLab:::.mk_detect(X, true)$detect, 20)
})

test_that("the adjusted Rand index is 1 for equal partitions and handles relabelling", {
    expect_equal(MokkenLab:::.mk_adjusted_rand(c(1, 1, 2, 2, 3), c("x", "x", "y", "y", "z")), 1)
    expect_lt(MokkenLab:::.mk_adjusted_rand(c(1, 1, 2, 2), c(1, 2, 1, 2)), 0.01)
})

test_that("the adjusted-boxplot fences widen on the long tail", {
    withr::local_seed(3)
    x <- stats::rexp(500)
    f <- MokkenLab:::.mk_fences(x)
    expect_gt(f$upper2, f$upper1)
    expect_gt(f$lower2, f$lower1)
})

test_that("the medcouple treats values tied at the median in a balanced way", {
    # jamovi audit of 1.1.0: a symmetric sample with ties must give 0.
    # ES: Auditoría de jamovi de 1.1.0: una muestra simétrica con empates
    # debe dar 0.
    expect_equal(MokkenLab:::.mk_medcouple(c(1, 2, 2, 2, 3)), 0)
    expect_equal(MokkenLab:::.mk_medcouple(c(0, 1, 1, 1, 1, 2)), 0)
    withr::local_seed(11)
    for (k in 1:20) {
        x <- sample(0:6, 41, replace = TRUE, prob = c(1, 2, 4, 6, 3, 2, 1))
        expect_equal(MokkenLab:::.mk_medcouple(-x), -MokkenLab:::.mk_medcouple(x), info = paste("sample", k))
    }
})

test_that("the medcouple matches robustbase::mc() on tied and continuous data", {
    skip_if_not_installed("robustbase")
    withr::local_seed(5)
    # Odd sample sizes: with an even number of kernel values robustbase takes
    # the lower middle value and MokkenLab the mean of the two, which differ
    # only in the fourth decimal.
    # ES: Tamaños impares: con un número par de valores del núcleo robustbase
    # toma el valor central inferior y MokkenLab la media de los dos.
    samples <- list(c(1, 2, 2, 2, 3), c(1, 1, 2, 2, 2, 5, 9),
                    sample(0:4, 61, replace = TRUE), round(stats::rexp(81), 1), stats::rexp(201))
    for (k in seq_along(samples))
        expect_equal(MokkenLab:::.mk_medcouple(samples[[k]]),
                     suppressMessages(robustbase::mc(samples[[k]], doReflect = FALSE)), tolerance = 1e-8, info = paste("sample", k))
})

test_that("Ht uses one definition of dichotomous items, whatever their coding", {
    withr::local_seed(8)
    X <- matrix(stats::rbinom(600, 1, rep(seq(0.2, 0.8, length.out = 6), each = 100)), 100, 6)
    h01 <- MokkenLab:::.mk_person_fit(X, 0)$Ht
    expect_true(any(is.finite(h01)))
    expect_true(MokkenLab:::.mk_two_valued(X + 1))
    expect_equal(MokkenLab:::.mk_person_fit(X + 1, 0)$Ht[is.finite(h01)], h01[is.finite(h01)])
    expect_equal(MokkenLab:::.mk_person_fit(2 * X, 0)$Ht, h01)
    expect_false(MokkenLab:::.mk_two_valued(cbind(X, c(0:2, rep(1, 97)))))
})

test_that("DETECT from cached covariances equals the one-step computation", {
    X <- as.matrix(edgeTwoDimData())
    part <- rep(c("a", "b"), length.out = ncol(X))
    cc <- MokkenLab:::.mk_ccov(X)
    expect_equal(MokkenLab:::.mk_detect_score(cc, part), MokkenLab:::.mk_detect(X, part))
})
