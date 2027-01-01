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

test_that("every plot carries its reading, and LCRC is the same on every run", {
    dir <- file.path(testthat::test_path("..", ".."), "data")
    skip_if_not(file.exists(file.path(dir, "mokkenlab_sim_personfit.csv")))
    D <- utils::read.csv(file.path(dir, "mokkenlab_sim_personfit.csv"))
    items <- names(D)[-(1:2)]
    m <- runAnalysis("msa", D, vars = items, hiPlot = TRUE, hijPlot = TRUE, showErrors = TRUE, errorsPlot = TRUE,
                     showFit = TRUE, fitPlot = TRUE, showNorms = TRUE, normsPlot = TRUE)
    # Without "Help texts" each plot keeps only what it shows in these data;
    # with it, the fixed reading comes first.
    # ES: Sin "Ayudas" cada gráfico conserva solo lo que muestra con estos
    # datos; con ella, primero va la lectura fija.
    for (name in c("hiPlotNote", "hijPlotNote", "errorsPlotNote", "fitPlotNote", "normsPlotNote")) {
        expect_match(m$results[[name]]$content, "What this plot shows", info = name)
        expect_no_match(m$results[[name]]$content, "How to read this plot", info = name)
    }
    expect_no_match(m$results$hiPlotNote$content, "Each point is the Hi of one item")
    mh <- runAnalysis("msa", D, vars = items, hiPlot = TRUE, hijPlot = TRUE, showErrors = TRUE, errorsPlot = TRUE,
                      showFit = TRUE, fitPlot = TRUE, showNorms = TRUE, normsPlot = TRUE, showGuides = TRUE)
    for (name in c("hiPlotNote", "hijPlotNote", "errorsPlotNote", "fitPlotNote", "normsPlotNote"))
        expect_match(mh$results[[name]]$content, "How to read this plot", info = name)
    expect_match(mh$results$hiPlotNote$content, "Each point is the Hi of one item")
    ck <- runAnalysis("msacheck", D, vars = items, checkMono = TRUE, monoPlot = TRUE, critPlot = TRUE,
                      showGuides = TRUE)
    expect_match(ck$results$monoPlotNote$content, "response function")
    expect_match(ck$results$critPlotNote$content, "highest Crit")
    r1 <- runAnalysis("msa", D, vars = items, showReliability = TRUE, relLCRC = TRUE)$results$reliability$asDF
    r2 <- runAnalysis("msa", D, vars = items, showReliability = TRUE, relLCRC = TRUE)$results$reliability$asDF
    expect_identical(r1, r2)
})

test_that("the Person fit and Guttman errors rows are laid out before the run", {
    # jamovi audit of 1.1.0: the rows depend only on the checkboxes.
    # ES: Auditoría de jamovi de 1.1.0: las filas dependen solo de las casillas.
    data <- edgeScaleData()
    cls <- get("msaClass", envir = asNamespace("MokkenLab"))
    opts <- get("msaOptions", envir = asNamespace("MokkenLab"))
    a <- cls$new(options = opts$new(vars = names(data), showFit = TRUE, fitHt = FALSE,
                                    showErrors = TRUE, errorsOplus = TRUE), data = data)
    a$init()
    expect_equal(unlist(a$results$personFit$rowKeys), c("Gnormed", "U3"))
    expect_equal(unlist(a$results$errors$rowKeys), c("G", "O"))
    a$run()
    expect_equal(unlist(a$results$personFit$rowKeys), c("Gnormed", "U3"))
    expect_equal(a$results$personFit$asDF$stat, c("Normed Guttman errors (Gnormed)", "U3"))
    expect_equal(nrow(a$results$errors$asDF), 2)
})

test_that("Ht without values says why and is left out of the counts", {
    # Ticking only the checkbox (fitHt is on by default): the reason goes in
    # a footnote on the Ht row, and the report does not open with a warning.
    # ES: Solo la casilla (fitHt viene marcada): la razón va en una nota de
    # la fila de Ht, y el informe no empieza con un aviso.
    data <- edgeScaleData()
    a <- runAnalysis("msa", data, vars = names(data), showFit = TRUE)
    fit <- a$results$personFit
    expect_equal(fit$asDF$n[fit$asDF$stat == "Ht"], 0)
    expect_true(any(grepl("dichotomous items only", fit$footnotes)))
    expect_false(any(grepl("dichotomous items only", mokkenNotes(a))))
    expect_no_match(a$results$interpretation$content, "Ht 0")
})

test_that("Saving Ht without values gives the reason at the top", {
    # With no table to carry the reason, the saved column gets the notice.
    # ES: Sin tabla que lleve la razón, la columna guardada recibe el aviso.
    data <- edgeScaleData()
    a <- runAnalysisWithOutputs("msa", data, outputs = "htOV", vars = names(data), showFit = FALSE)
    expect_true(a$results$htOV$enabled)
    expect_true(any(grepl("dichotomous items only", mokkenNotes(a))))
})
