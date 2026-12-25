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
# Stress tests: small samples, dichotomous items, missing values and the
# bundled datasets end to end. Each run must finish or stop with a MokkenLab
# message, never a raw R error.
# ES: Pruebas de estrés: muestras pequeñas, ítems dicotómicos, valores
# perdidos y los conjuntos incluidos de punta a punta. Cada ejecución debe
# terminar o detenerse con un mensaje de MokkenLab, nunca un error crudo de R.
# -----------------------------------------------------------------------------

finishesOrExplains <- function(expr) {
    result <- tryCatch({ force(expr); "ok" }, error = function(e) conditionMessage(e))
    expect_true(identical(result, "ok") || grepl("MokkenLab|Select|items|cases|subject|score", result), info = result)
}

test_that("small samples finish or explain", {
    for (n in c(40, 15, 6)) {
        data <- edgeScaleData(n = n)
        finishesOrExplains(runAnalysis("msa", data, vars = names(data), showReliability = TRUE, relLCRC = TRUE))
        finishesOrExplains(runAnalysis("aisp", data, vars = names(data)))
        finishesOrExplains(runAnalysis("msacheck", data, vars = names(data), checkIIO = TRUE, checkCA = TRUE))
    }
})

test_that("bundled datasets run end to end", {
    dir <- system.file("extdata", package = "MokkenLab")
    if (!nzchar(dir) || !file.exists(file.path(dir, "mokkenlab_ds14.csv")))
        dir <- file.path(testthat::test_path("..", ".."), "data")
    skip_if_not(file.exists(file.path(dir, "mokkenlab_ds14.csv")))
    ds14 <- utils::read.csv(file.path(dir, "mokkenlab_ds14.csv"))
    items <- names(ds14)[3:16]
    a <- runAnalysis("msa", ds14, vars = items, negItems = c("Si1", "Si3"), naHandling = "twoway", groupVar = "Male")
    expect_true(a$results$scale$isFilled())
    b <- runAnalysis("aisp", ds14, vars = items, negItems = c("Si1", "Si3"), lowerbound = 0.4)
    expect_equal(nrow(b$results$scales$asDF), 2)
    tr <- utils::read.csv(file.path(dir, "mokkenlab_transreas.csv"))
    expect_true(runAnalysis("msa", tr, vars = names(tr)[-1], showBounds = TRUE)$results$bounds$isFilled())
    au <- utils::read.csv(file.path(dir, "mokkenlab_autonomy.csv"))
    expect_equal(nrow(runAnalysis("mlmsa", au, subject = "Teacher", vars = names(au)[-1])$results$scale$asDF), 3)
    trog <- utils::read.csv(file.path(dir, "mokkenlab_trog.csv"))
    c3 <- runAnalysis("msacheck", trog, vars = names(trog)[1:24], checkMono = FALSE, checkIIO = TRUE,
                      iioItemSelection = FALSE, iioOrder = "clusters", iioClusterSize = 4L)
    expect_equal(nrow(c3$results$iioClusters$asDF), 6)
})

test_that("simulated datasets give the answers documented in data/README.md", {
    dir <- file.path(testthat::test_path("..", ".."), "data")
    skip_if_not(file.exists(file.path(dir, "mokkenlab_sim_subscales.csv")))
    sim <- utils::read.csv(file.path(dir, "mokkenlab_sim_subscales.csv"))
    s <- list(list(label = "A", vars = paste0("A", 1:4)), list(label = "B", vars = paste0("B", 1:4)),
              list(label = "C", vars = paste0("C", 1:4)))
    a <- runAnalysis("subscales", sim, subscales = s, negItems = "C2", showDetect = TRUE)
    cross <- a$results$crossHi$asDF
    expect_equal(cross$item[cross$verdict != cross$verdict[1]], "B4")
    expect_gt(a$results$detect$asDF$detect[2], a$results$detect$asDF$detect[1])
    # Without declaring C2 as reversed, C2 is the only item flagged as
    # possibly reversed, and C3/C4 are not sent to a subscale where they also
    # stay below c; only B4 reaches c elsewhere.
    b <- runAnalysis("subscales", sim, subscales = s, showDetect = FALSE)
    cross <- b$results$crossHi$asDF
    expect_match(cross$verdict[cross$item == "C2"], "reversed")
    expect_equal(cross$item[grepl("better", cross$verdict)], "B4")
    expect_false(any(grepl("-0.00", b$results$keySummary$content, fixed = TRUE)))
    expect_match(b$results$keySummary$content, "C2")
    g <- runAnalysis("subscales", sim, subscales = s, negItems = "C2", showGuides = TRUE, showDetect = TRUE,
                     showAisp = TRUE)
    for (name in c("scalesGuide", "crossGuide", "betweenGuide", "detectGuide", "aispGuide"))
        expect_true(nzchar(g$results[[name]]$content), info = name)
    expect_match(g$results$interpretation$content, "weakest item is B4")
    pf <- utils::read.csv(file.path(dir, "mokkenlab_sim_personfit.csv"))
    fit <- MokkenLab:::.mk_person_fit(as.matrix(pf[, -(1:2)]), 0)
    fences <- MokkenLab:::.mk_fences(fit$Ht)
    expect_true(all(fit$Ht[pf$aberrant == 1] < fences$lower2))
    m <- runAnalysis("msa", pf, vars = names(pf)[-(1:2)], showFit = TRUE, fitHt = TRUE, showGuides = TRUE,
                     showErrors = TRUE, errorsOplus = TRUE)
    expect_true(nzchar(m$results$fitGuide$content))
    expect_match(m$results$interpretation$content, "flagged by every statistic")
    expect_match(m$results$interpretation$content, "no person-fit value")
})

test_that("an entirely empty dataset stops with a MokkenLab message", {
    empty <- edgeScaleData()[0, ]
    for (name in c("msa", "aisp", "msacheck"))
        expect_error(runAnalysis(name, empty, vars = names(empty)), "No data are available", info = name)
    two <- edgeTwoLevelData()[0, ]
    expect_error(runAnalysis("mlmsa", two, subject = "Subject", vars = paste0("r", 1:5)), "No data are available")
})
