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
# Theoretical Subscales edge-case tests.
# ES: Pruebas de casos límite de Subescalas teóricas.
# -----------------------------------------------------------------------------

twoSubscales <- function(data) {
    items <- names(data)
    list(list(label = "Odd", vars = items[c(TRUE, FALSE)]), list(label = "Even", vars = items[c(FALSE, TRUE)]))
}

test_that("subscales fills every table for a two-dimensional structure", {
    data <- edgeTwoDimData()
    a <- runAnalysis("subscales", data, subscales = twoSubscales(data), showIIO = TRUE, showChoicesGuide = TRUE)
    scales <- a$results$scales$asDF
    expect_equal(scales$subscale, c("Odd", "Even"))
    expect_true(all(scales$est > 0.3))
    cross <- a$results$crossHi$asDF
    expect_equal(nrow(cross), ncol(data))
    expect_true(all(cross$verdict == "Fits its subscale"))
    expect_equal(nrow(a$results$between$asDF), 2)
    detect <- a$results$detect$asDF
    expect_equal(nrow(detect), 2)
    expect_gt(detect$detect[1], detect$detect[2] - 1e-8)
    expect_equal(nrow(a$results$aisp$asDF), ncol(data))
    expect_false(grepl("[missing text", a$results$interpretation$content, fixed = TRUE))
    expect_true(renders(a, "crossHiPlot", ".plotCrossHi"))
    expect_match(a$results$reproducibilityCode$content, "coefH\\(X\\[")
})

test_that("an item assigned to the wrong subscale is pointed out", {
    data <- edgeTwoDimData()
    s <- twoSubscales(data)
    s[[1]]$vars <- c(s[[1]]$vars, "item2")
    s[[2]]$vars <- setdiff(s[[2]]$vars, "item2")
    a <- runAnalysis("subscales", data, subscales = s)
    cross <- a$results$crossHi$asDF
    expect_match(cross$verdict[cross$item == "item2"], "Even")
    expect_match(a$results$keySummary$content, "scale better with another subscale")
})

test_that("subscales rejects structures that are not a partition", {
    data <- edgeTwoDimData()
    s <- twoSubscales(data)
    s[[2]]$vars <- c(s[[2]]$vars, "item1")
    expectRejects(runAnalysis("subscales", data, subscales = s), "more than one subscale")
    expectRejects(runAnalysis("subscales", data, subscales = list(list(label = "A", vars = names(data)))),
                  "at least two subscales")
    expectRejects(runAnalysis("subscales", data, subscales = list(list(label = "A", vars = names(data)[1:9]),
                                                                  list(label = "B", vars = names(data)[10]))),
                  "fewer than two items")
    s2 <- twoSubscales(data)
    s2[[2]]$label <- "Odd"
    expectRejects(runAnalysis("subscales", data, subscales = s2), "same name")
})

test_that("subscales reports in Spanish", {
    data <- edgeTwoDimData()
    a <- runAnalysisIn("es", "subscales", data, subscales = twoSubscales(data))
    expect_true("Casos usados" %in% a$results$summary$asDF$element)
    expect_false(grepl("[missing text", a$results$interpretation$content, fixed = TRUE))
})

test_that("subscales works with missing values and two-way imputation", {
    data <- edgeMissingData()
    s <- list(list(label = "A", vars = names(data)[1:4]), list(label = "B", vars = names(data)[5:8]))
    a <- runAnalysis("subscales", data, subscales = s, naHandling = "twoway")
    expect_equal(nrow(a$results$scales$asDF), 2)
})

test_that("an unnamed subscale takes a free default name", {
    # jamovi audit of 1.1.0: "Subscale 3" typed or kept must not collide with
    # the default name of a subscale without one.
    # ES: Auditoría de jamovi de 1.1.0: un nombre por defecto no choca con
    # "Subscale 3" ya presente.
    data <- edgeTwoDimData()
    s <- twoSubscales(data)
    s[[1]]$label <- "Subscale 1"
    s[[2]]$label <- ""
    s <- list(s[[2]], s[[1]])
    a <- runAnalysis("subscales", data, subscales = s, showDetect = TRUE, showAisp = TRUE)
    expect_setequal(a$results$scales$asDF$subscale, c("Subscale 1", "Subscale 2"))
    expect_equal(nrow(a$results$detect$asDF), 2)
})
