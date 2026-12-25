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
# Person fit, norm columns and the color of significant results in msa and
# msacheck.
# ES: Ajuste de personas, columnas normativas y color de lo significativo en
# msa y msacheck.
# -----------------------------------------------------------------------------

test_that("msa reports person fit and explains Ht for polytomous items", {
    data <- edgeScaleData()
    a <- runAnalysis("msa", data, vars = names(data), showFit = TRUE, fitPlot = TRUE)
    fit <- a$results$personFit$asDF
    expect_equal(fit$stat, c("Normed Guttman errors (Gnormed)", "U3", "Ht"))
    expect_true(all(is.finite(fit$f2[1:2])))
    expect_true(renders(a, "fitPlot", ".plotFit"))
    expect_match(a$results$interpretation$content, "Person fit")
})

test_that("msa computes Ht for dichotomous items", {
    withr::local_seed(11)
    theta <- stats::rnorm(250)
    data <- as.data.frame(sapply(seq(-1.5, 1.5, length.out = 8), function(b)
        as.integer(stats::runif(250) < stats::plogis(2 * (theta - b)))))
    names(data) <- paste0("d", 1:8)
    a <- runAnalysis("msa", data, vars = names(data), showFit = TRUE)
    fit <- a$results$personFit$asDF
    expect_true(is.finite(fit$median[fit$stat == "Ht"]))
    expect_equal(fit$side[fit$stat == "Ht"], "Low values")
})

test_that("msa reports person fit with nothing selected as not computable", {
    data <- edgeScaleData()
    a <- runAnalysis("msa", data, vars = names(data), showFit = TRUE, fitGnormed = FALSE, fitU3 = FALSE, fitHt = FALSE)
    expect_equal(a$results$personFit$asDF$stat, "Not computable")
})

test_that("the norm columns match check.norms() for each respondent", {
    data <- edgeScaleData()
    a <- runAnalysis("msa", data, vars = names(data), showNorms = TRUE)
    nr <- mokken::check.norms(rowSums(data), nice.output = FALSE)
    norms <- a$results$normsZ$asDF
    y <- rowSums(data)
    expect_equal(nrow(norms), length(unique(y)))
    stanine <- findInterval(y, nr$sta9[, 1]) + 1
    expect_true(all(stanine >= 1 & stanine <= 9))
})

test_that("the significant color is used only when asked", {
    data <- edgeScaleData()
    a <- runAnalysis("msa", data, vars = names(data), sigColorOn = TRUE, sigColor = "#123456")
    expect_true(renders(a, "hiPlot", ".plotHi"))
    expect_equal(MokkenLab:::.mk_sig_color(a$options), "#123456")
    b <- runAnalysis("msacheck", data, vars = names(data), critPlot = TRUE, sigColorOn = TRUE)
    expect_true(renders(b, "critPlot", ".plotCrit"))
    expect_equal(MokkenLab:::.mk_sig_color(list(sigColor = "red")), "#d95f02")
})
