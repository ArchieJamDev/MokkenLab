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
# Theoretical Subscales.
# ES: Subescalas teóricas.
#
# Evaluates a partition of the items into subscales defined by the user:
# coefH() within each subscale (with standard errors and intervals),
# check.reliability(), check.monotonicity() and check.iio() within each
# subscale, the scalability of every item with every subscale and between
# subscales (R/nirt-helpers.R), confirmatory DETECT and the agreement with
# aisp() over all the items. It does not replace a confirmatory factor
# analysis: there are no fit indices and no cross-loadings, and scalability
# does not imply unidimensionality (Smits et al., 2012).
#
# ES: Evalúa una partición de los ítems en subescalas definidas por el
# usuario: coefH() dentro de cada subescala, fiabilidad, monotonicidad y
# orden invariante dentro de cada subescala, la escalabilidad de cada ítem
# con cada subescala y entre subescalas, DETECT confirmatorio y el acuerdo
# con aisp() sobre todos los ítems. No reemplaza un análisis factorial
# confirmatorio.
#
# Workflow
#   1. Read the subscales and validate them (Category A)
#   2. Prepare the items of every subscale together
#   3. Coefficients, reliability and checks within each subscale
#   4. Item scalability with each subscale; scalability between subscales
#   5. Confirmatory DETECT and automated item selection
#   6. Subscale scores, plot, interpretation, key findings, record
#
# Error policy (CODE_STYLE.md §19.1):
#   Category A - fewer than two subscales, a subscale with fewer than two
#     items, an item in two subscales, two subscales with the same name, or
#     any failure of the item preparation -> jmvcore::reject().
#   Category B - a subscale whose coefficients or checks fail, DETECT or the
#     automated selection failing -> the row stays with "Not computable" and
#     a footnote naming the reason.
#
# ES: Política de errores: Categoría A -> jmvcore::reject(); Categoría B ->
# la fila queda con "No computable" y una nota al pie con la razón.
# -----------------------------------------------------------------------------

subscalesClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "subscalesClass",
    inherit = subscalesBase,
    private = list(

        .key = NULL,
        .addKey = function(type, text) {
            if (!is.null(private$.key) && length(text) > 0)
                private$.key[[type]] <- c(private$.key[[type]], text)
        },

        # ---------------------------------------------------------------------
        # The subscales as the user defined them: labels (a default name for
        # an unnamed one) and items, keeping every subscale that has items.
        # ES: Las subescalas como las definió el usuario: nombres (uno por
        # defecto si falta) e ítems, conservando cada subescala con ítems.
        # ---------------------------------------------------------------------
        .structure = function() {
            labels <- character(0)
            items <- list()
            subs <- self$options$subscales
            typed <- vapply(subs, function(s) trimws(paste(as.character(unlist(s$label)), collapse = " ")), character(1))
            typed[is.na(typed)] <- ""
            # A missing name takes the first "Subscale k" no other subscale
            # uses, so it never collides with a name already in the list.
            # ES: Un nombre faltante toma el primer "Subscale k" que ninguna
            # otra subescala usa, así nunca choca con uno de la lista.
            used <- typed[nzchar(typed)]
            next_k <- 1
            for (k in seq_along(subs)) {
                if (nzchar(typed[k]))
                    next
                while (paste("Subscale", next_k) %in% used)
                    next_k <- next_k + 1
                typed[k] <- paste("Subscale", next_k)
                used <- c(used, typed[k])
            }
            for (k in seq_along(subs)) {
                vars <- as.character(unlist(subs[[k]]$vars))
                vars <- vars[!is.na(vars) & nzchar(vars)]
                if (length(vars) == 0)
                    next
                labels <- c(labels, typed[k])
                items[[length(items) + 1]] <- vars
            }
            all <- unlist(items)
            list(labels = labels, items = items, all = unique(all),
                 duplicated = unique(all[duplicated(all)]),
                 membership = if (length(all) > 0) stats::setNames(rep(labels, lengths(items)), all) else character(0))
        },

        # ---------------------------------------------------------------------
        # Rows and columns known from the options, laid out before .run() so
        # the tables do not change shape when the results arrive.
        # ES: Filas y columnas que se conocen por las opciones, dispuestas
        # antes de .run() para que las tablas no cambien de forma.
        # ---------------------------------------------------------------------
        .init = function() {
            st <- private$.structure()
            if (length(st$labels) == 0)
                return()
            . <- .mk_lang(self$options)$tr
            items <- st$all
            for (k in seq_along(st$labels))
                self$results$scales$addRow(rowKey = k, values = list(subscale = st$labels[k]))
            for (k in seq_along(st$labels))
                self$results$crossHi$addColumn(name = paste0("s", k), index = 2 + k, title = st$labels[k], type = "number",
                                               format = "zto", superTitle = .("Hi with each subscale"))
            for (i in seq_along(items))
                self$results$crossHi$addRow(rowKey = items[i], values = list(item = items[i],
                                                                              own = st$membership[[items[i]]]))
            for (k in seq_along(st$labels)) {
                self$results$between$addColumn(name = paste0("s", k), title = st$labels[k], type = "number",
                                               format = "zto")
            }
            for (k in seq_along(st$labels))
                self$results$between$addRow(rowKey = k, values = list(subscale = st$labels[k]))
            self$results$detect$addRow(rowKey = "theory", values = list(partition = .("Theoretical subscales")))
            if (isTRUE(self$options$showAisp))
                self$results$detect$addRow(rowKey = "aisp", values = list(
                    partition = sprintf(.("Automated item selection (c = %s)"),
                                        .mk_fmt_num(self$options$lowerbound, 2))))
            for (i in seq_along(items))
                self$results$aisp$addRow(rowKey = items[i], values = list(item = items[i],
                                                                           own = st$membership[[items[i]]]))
        },

        .run = function() {

            lang <- .mk_lang(self$options)
            . <- tr <- lang$tr
            txt <- function(section, key) .mk_text(lang, section, key)

            st <- private$.structure()
            if (length(st$all) == 0) {
                self$results$intro$setContent(.mk_html_block(NULL, txt("subscales", "intro")))
                return()
            }
            private$.key <- list(findings = character(0), uncertain = character(0), warnings = character(0))

            # -----------------------------------------------------------------
            # Validation of the structure (Category A).
            # ES: Validación de la estructura (Categoría A).
            # -----------------------------------------------------------------
            if (length(st$duplicated) > 0)
                jmvcore::reject(sprintf(txt("subscales", "duplicated"), paste(st$duplicated, collapse = ", ")))
            if (anyDuplicated(st$labels) > 0)
                jmvcore::reject(sprintf(txt("subscales", "duplicated_names"),
                                        paste(unique(st$labels[duplicated(st$labels)]), collapse = ", ")))
            small <- st$labels[lengths(st$items) < 2]
            if (length(small) > 0)
                jmvcore::reject(sprintf(txt("subscales", "small_subscale"), paste(small, collapse = ", ")))
            if (length(st$labels) < 2)
                jmvcore::reject(txt("subscales", "too_few_subscales"))

            prep <- .mk_prepare_items(self$data, st$all, self$options, min_items = 4)
            if (!isTRUE(prep$ok))
                .mk_reject_prep(lang, prep)
            X <- as.matrix(prep$data)
            items <- colnames(X)
            membership <- unname(st$membership[items])
            level <- as.numeric(self$options$ciWidth) / 100
            c_bound <- as.numeric(self$options$lowerbound)
            warnings <- character(0)

            if (isTRUE(self$options$showGuides)) {
                guides <- c(scalesGuide = "sub_scales", crossGuide = "sub_cross", betweenGuide = "sub_between",
                            detectGuide = "sub_detect", aispGuide = "sub_aisp")
                for (name in names(guides))
                    self$results[[name]]$setContent(.mk_guide_block(lang, guides[[name]]))
            }
            if (isTRUE(self$options$showChoicesGuide))
                self$results$choicesGuide$setContent(.mk_choices_guide(lang,
                    .mk_data_choices(lang, self$options, prep)))

            private$.fillSummary(lang, prep, st)

            # -----------------------------------------------------------------
            # Each subscale (Category B per row).
            # ES: Cada subescala (Categoría B por fila).
            # -----------------------------------------------------------------
            per <- list()
            for (k in seq_along(st$labels)) {
                private$.checkpoint()
                res <- private$.runSubscale(k, X[, st$items[[k]], drop = FALSE], st$labels[k], level, lang, tr, txt)
                warnings <- c(warnings, res$warnings)
                per[[k]] <- res
            }
            self$results$scales$setNote("scales", txt("subscales", "scales_note"))
            if (isTRUE(self$options$showMono))
                self$results$scales$setNote("mono", txt("subscales", "mono_note"))
            if (isTRUE(self$options$showIIO))
                self$results$scales$setNote("iio", txt("subscales", "iio_note"))

            # -----------------------------------------------------------------
            # Item scalability with each subscale, and between subscales.
            # ES: Escalabilidad de cada ítem con cada subescala, y entre
            # subescalas.
            # -----------------------------------------------------------------
            cross <- .mk_hi_by_set(X, membership)
            cross <- cross[, st$labels, drop = FALSE]
            items_eval <- private$.fillCross(lang, tr, txt, items, membership, cross, st, c_bound)
            between <- .mk_h_between_sets(X, membership)[st$labels, st$labels, drop = FALSE]
            if (isTRUE(self$options$showBetween)) {
                for (a in seq_along(st$labels)) {
                    values <- list()
                    for (b in seq_along(st$labels))
                        values[[paste0("s", b)]] <- .mk_clean_num(between[a, b])
                    self$results$between$setRow(rowKey = a, values = values)
                }
                self$results$between$setNote("between", txt("subscales", "between_note"))
            }

            # -----------------------------------------------------------------
            # Automated item selection and confirmatory DETECT.
            # ES: Selección automática y DETECT confirmatorio.
            # -----------------------------------------------------------------
            aisp_part <- NULL
            ari <- NA_real_
            if (isTRUE(self$options$showAisp) || isTRUE(self$options$showDetect)) {
                if (isTRUE(self$options$showAisp)) {
                    fit <- .mk_cached_capture(self$results$cacheStore, "aisp", list(X, lowerbound = c_bound), mokken::aisp,
                                              extract = function(v) as.integer(v[, 1]))
                    warnings <- c(warnings, fit$warnings)
                    if (is.null(fit$value)) {
                        self$results$aisp$addFootnote(rowKey = items[1], col = "scale",
                                                      sprintf(txt("subscales", "aisp_failed"), fit$error))
                        self$results$aisp$setRow(rowKey = items[1], values = list(scale = txt("common", "not_computable")))
                    } else {
                        scale <- fit$value
                        # Unscalable items are sets of one item.
                        # ES: Los ítems no escalables son conjuntos de un ítem.
                        aisp_part <- ifelse(scale == 0, paste0("0:", items), as.character(scale))
                        ari <- .mk_adjusted_rand(membership, aisp_part)
                        for (i in seq_along(items))
                            self$results$aisp$setRow(rowKey = items[i], values = list(
                                scale = if (scale[i] == 0) txt("subscales", "aisp_unscalable") else as.character(scale[i])))
                        self$results$aisp$setNote("aisp", sprintf(txt("subscales", "aisp_note"),
                                                                  .mk_fmt_num(c_bound, 2), .mk_fmt_num(ari, 2)))
                        private$.addKey("findings", sprintf(txt("subscales", "key_aisp"), .mk_fmt_num(ari, 2)))
                    }
                }
            }
            detect <- NULL
            detect_aisp <- NULL
            if (isTRUE(self$options$showDetect)) {
                detect <- private$.runDetect("theory", X, membership, lang, tr, txt)
                if (!is.null(aisp_part))
                    detect_aisp <- private$.runDetect("aisp", X, aisp_part, lang, tr, txt)
                else if (isTRUE(self$options$showAisp))
                    self$results$detect$setRow(rowKey = "aisp", values = list(reading = txt("common", "not_computable")))
                self$results$detect$setNote("detect", txt("subscales", "detect_note"))
            }

            # -----------------------------------------------------------------
            # Subscale scores written to the dataset, on jamovi's row numbers.
            # ES: Puntuaciones de las subescalas guardadas en el conjunto de
            # datos, con los números de fila de jamovi.
            # -----------------------------------------------------------------
            output <- self$results$scoresOV
            if (isTRUE(output$enabled) && output$isNotFilled()) {
                keys <- seq_along(st$labels)
                output$set(keys = keys, titles = st$labels, descriptions = rep(txt("subscales", "scores_note"), length(keys)),
                           measureTypes = rep("continuous", length(keys)))
                output$setRowNums(rownames(prep$data))
                for (k in keys)
                    output$setValues(index = k, as.numeric(rowSums(X[, st$items[[k]], drop = FALSE])))
            }

            # -----------------------------------------------------------------
            # Heat map of item scalability with each subscale.
            # ES: Mapa de calor de la escalabilidad de cada ítem con cada
            # subescala.
            # -----------------------------------------------------------------
            if (isTRUE(self$options$crossHiPlot)) {
                grid <- expand.grid(i = seq_along(items), k = seq_along(st$labels))
                .mk_set_size(self$results$crossHiPlot, self$options, max(450, 90 * length(st$labels) + 260),
                             max(360, 26 * length(items) + 160))
                self$results$crossHiPlot$setState(list(
                    data = data.frame(item = items[grid$i], subscale = st$labels[grid$k],
                                      h = cross[cbind(grid$i, grid$k)],
                                      own = membership[grid$i] == st$labels[grid$k],
                                      stringsAsFactors = FALSE),
                    items = items, labels = st$labels, legend = "Hi"))
                own_k <- match(membership, st$labels)
                elsewhere <- items[vapply(seq_along(items), function(i) {
                    r <- cross[i, ]
                    any(is.finite(r)) && is.finite(r[own_k[i]]) && which.max(r) != own_k[i]
                }, logical(1))]
                self$results$crossHiPlotNote$setContent(.mk_plot_note(help = isTRUE(self$options$showGuides), lang, "cross", if (length(elsewhere) > 0)
                    sprintf(txt("plots", "cross_moves"), paste(elsewhere, collapse = ", "))
                    else txt("plots", "cross_ok")))
            }

            # -----------------------------------------------------------------
            # Interpretation, key findings, record, notices.
            # ES: Interpretación, hallazgos clave, registro, avisos.
            # -----------------------------------------------------------------
            private$.interpret(lang, txt, st, per, items_eval, between, detect, detect_aisp, ari, c_bound)
            for (section in .mk_failed_sections(self$results, lang))
                private$.addKey("warnings", sprintf(txt("common", "key_failed"), section))
            if (isTRUE(self$options$showKeySummary))
                self$results$keySummary$setContent(.mk_key_summary(lang, private$.key))
            if (isTRUE(self$options$showRepro))
                private$.fillRepro(lang, prep, st, c_bound, level)
            .mk_insert_notices(self$results, self$options, .mk_translate_notices(warnings, lang))
        },

        # ---------------------------------------------------------------------
        # Summary table.
        # ES: Tabla de resumen.
        # ---------------------------------------------------------------------
        .fillSummary = function(lang, prep, st) {
            . <- tr <- lang$tr
            rows <- list(
                list(.("Subscales"), as.character(length(st$labels))),
                list(.("Items"), as.character(length(st$all))),
                list(.("Cases used"), .mk_cases_label(tr, prep)),
                list(.("Score range"), sprintf("%s – %s", .mk_fmt_num(prep$range[1], 0), .mk_fmt_num(prep$range[2], 0))),
                list(.("Lower bound c"), .mk_fmt_num(self$options$lowerbound, 2)),
                list(.("Negatively worded items (reversed)"), .mk_reversed_label(tr, prep)))
            for (i in seq_along(rows))
                .mk_add_row(self$results$summary, i, list(element = rows[[i]][[1]], value = rows[[i]][[2]]))
        },

        # ---------------------------------------------------------------------
        # One subscale: coefH(), check.reliability(), check.monotonicity() and
        # check.iio() on its items. Returns its numbers for the
        # interpretation.
        # ES: Una subescala: coefH(), fiabilidad, monotonicidad y orden
        # invariante con sus ítems. Devuelve sus números para la
        # interpretación.
        # ---------------------------------------------------------------------
        .runSubscale = function(k, Xs, label, level, lang, tr, txt) {
            . <- tr
            table <- self$results$scales
            store <- self$results$cacheStore
            out <- list(label = label, h = NA_real_, mono_sig = NA_integer_, warnings = character(0))
            values <- list(nitems = ncol(Xs))
            fit <- .mk_cached_capture(store, "coefH", list(Xs, se = TRUE, nice.output = FALSE, results = FALSE),
                                      mokken::coefH, extract = .mk_keep(c("H", "se.H", "Hi")))
            out$warnings <- c(out$warnings, fit$warnings)
            if (is.null(fit$value)) {
                table$setRow(rowKey = k, values = list(nitems = ncol(Xs), strength = txt("common", "not_computable")))
                table$addFootnote(rowKey = k, col = "est", sprintf(txt("subscales", "scale_failed"), fit$error))
                return(out)
            }
            h <- .mk_clean_num(fit$value$H)
            se <- .mk_clean_num(fit$value$se.H)
            ci <- .mk_ci(h, se, level, self$options$typeCI)
            out$h <- h
            hi <- as.numeric(fit$value$Hi)
            out$n_items <- ncol(Xs)
            out$min_hi <- .mk_clean_num(min(hi))
            out$min_item <- colnames(Xs)[which.min(hi)]
            values <- c(values, list(est = h, se = se, lower = .mk_clean_num(ci$lower), upper = .mk_clean_num(ci$upper),
                                     minHi = .mk_clean_num(min(as.numeric(fit$value$Hi))),
                                     strength = .mk_h_label(lang, h)))
            if (isTRUE(self$options$showReliability)) {
                rel <- .mk_cached_capture(store, "check.reliability", list(Xs, MS = TRUE, alpha = FALSE, lambda.2 = FALSE,
                                          LCRC = FALSE), mokken::check.reliability, extract = .mk_keep("MS"))
                out$warnings <- c(out$warnings, rel$warnings)
                if (is.null(rel$value))
                    table$addFootnote(rowKey = k, col = "ms", sprintf(txt("subscales", "rel_failed"), rel$error))
                else {
                    values$ms <- .mk_clean_num(rel$value$MS)
                    out$ms <- values$ms
                }
            }
            if (isTRUE(self$options$showMono)) {
                mono <- .mk_cached_capture(store, "check.monotonicity", list(Xs), mokken::check.monotonicity,
                                           extract = function(v) {
                                               s <- as.matrix(summary(v))
                                               c(vi = sum(s[, "#vi"]), sig = sum(s[, "#zsig"]))
                                           })
                out$warnings <- c(out$warnings, mono$warnings)
                if (is.null(mono$value)) {
                    table$addFootnote(rowKey = k, col = "monoVi", sprintf(txt("subscales", "mono_failed"), mono$error))
                } else {
                    values$monoVi <- as.integer(mono$value[["vi"]])
                    values$monoSig <- as.integer(mono$value[["sig"]])
                    out$mono_sig <- as.integer(mono$value[["sig"]])
                }
            }
            if (isTRUE(self$options$showIIO)) {
                if (ncol(Xs) < 3) {
                    table$addFootnote(rowKey = k, col = "iioRemoved", txt("subscales", "iio_small"))
                } else {
                    iio <- .mk_cached_capture(store, "check.iio", list(Xs), mokken::check.iio,
                                              extract = function(v) {
                                                  s <- summary(v)
                                                  list(removed = length(v$items.removed), HT = s$HT)
                                              })
                    out$warnings <- c(out$warnings, iio$warnings)
                    if (is.null(iio$value)) {
                        table$addFootnote(rowKey = k, col = "iioRemoved", sprintf(txt("subscales", "iio_failed"), iio$error))
                    } else {
                        values$iioRemoved <- as.integer(iio$value$removed)
                        values$ht <- .mk_clean_num(iio$value$HT)
                    }
                }
            }
            table$setRow(rowKey = k, values = values)
            out
        },

        # ---------------------------------------------------------------------
        # Item scalability with each subscale and the reading of each item.
        # Returns the items below c in their subscale and those that scale
        # better with another.
        # ES: Escalabilidad de cada ítem con cada subescala y la lectura de
        # cada ítem. Devuelve los ítems por debajo de c en su subescala y los
        # que escalan mejor con otra.
        # ---------------------------------------------------------------------
        .fillCross = function(lang, tr, txt, items, membership, cross, st, c_bound) {
            low <- character(0)
            other <- character(0)
            negative <- character(0)
            moves <- list()
            for (i in seq_along(items)) {
                own_k <- match(membership[i], st$labels)
                own_h <- cross[i, own_k]
                rest <- cross[i, -own_k]
                best_k <- if (length(rest) > 0 && any(is.finite(rest))) setdiff(seq_along(st$labels), own_k)[which.max(rest)] else NA
                # Another subscale is suggested only when the item reaches c
                # there; a higher Hi that is still below c is no reason to move it.
                # ES: Solo se sugiere otra subescala si el ítem alcanza c en
                # ella; un Hi mayor pero aún bajo c no justifica moverlo.
                better <- !is.na(best_k) && is.finite(own_h) && cross[i, best_k] > own_h &&
                    cross[i, best_k] >= c_bound
                is_low <- is.finite(own_h) && own_h < c_bound
                is_negative <- is.finite(own_h) && own_h < 0
                if (is_low) low <- c(low, items[i])
                if (better) {
                    other <- c(other, items[i])
                    moves[[items[i]]] <- sprintf(txt("subscales", "interp_item_move"), items[i], .mk_fmt_num(own_h, 2),
                                                 st$labels[own_k], .mk_fmt_num(cross[i, best_k], 2), st$labels[best_k])
                }
                if (is_negative) negative <- c(negative, items[i])
                verdict <- if (is_low && better) sprintf(txt("subscales", "fit_low_other"), st$labels[best_k])
                           else if (better) sprintf(txt("subscales", "fit_other"), st$labels[best_k])
                           else if (is_negative) txt("subscales", "fit_negative")
                           else if (is_low) txt("subscales", "fit_low")
                           else txt("subscales", "fit_ok")
                if (isTRUE(self$options$showCrossHi)) {
                    values <- list(verdict = verdict)
                    for (k in seq_along(st$labels))
                        values[[paste0("s", k)]] <- .mk_clean_num(cross[i, k])
                    self$results$crossHi$setRow(rowKey = items[i], values = values)
                }
            }
            if (isTRUE(self$options$showCrossHi))
                self$results$crossHi$setNote("cross", txt("subscales", "cross_note"))
            list(low = low, other = other, negative = negative, moves = unlist(moves, use.names = FALSE))
        },

        # ---------------------------------------------------------------------
        # Confirmatory DETECT of one partition (Category B on failure).
        # ES: DETECT confirmatorio de una partición (Categoría B si falla).
        # ---------------------------------------------------------------------
        .runDetect = function(key, X, membership, lang, tr, txt) {
            table <- self$results$detect
            # The conditional covariances depend only on the item scores:
            # computed once, cached, and scored against each partition. The
            # checkpoint stays out of the cache key.
            # ES: Las covarianzas condicionales dependen solo de las
            # puntuaciones: se calculan una vez, se guardan en caché y se
            # evalúan con cada partición. El checkpoint queda fuera de la clave.
            checkpoint <- private$.checkpoint
            cc <- .mk_cached_capture(self$results$cacheStore, "ccov", list(X),
                                     function(X) .mk_ccov(X, checkpoint = checkpoint))
            res <- if (is.null(cc$value)) cc else .mk_capture(.mk_detect_score(cc$value, membership))
            if (is.null(res$value) || !is.finite(res$value$detect)) {
                table$setRow(rowKey = key, values = list(reading = txt("common", "not_computable")))
                table$addFootnote(rowKey = key, col = "detect", sprintf(txt("subscales", "detect_failed"),
                    if (is.null(res$error)) "NA" else res$error))
                return(NULL)
            }
            d <- res$value
            reading <- private$.detectReading(d, txt)
            table$setRow(rowKey = key, values = list(k = length(unique(membership)), detect = .mk_clean_num(d$detect),
                                                     assi = .mk_clean_num(d$assi), ratio = .mk_clean_num(d$ratio),
                                                     reading = reading))
            c(d[c("detect", "assi", "ratio")], reading = reading)
        },

        .detectReading = function(d, txt) {
            if (d$detect < 0)
                return(txt("subscales", "detect_negative"))
            band <- if (d$detect < 20) txt("subscales", "detect_uni")
                    else if (d$detect < 40) txt("subscales", "detect_weak")
                    else if (d$detect < 100) txt("subscales", "detect_moderate")
                    else txt("subscales", "detect_strong")
            if (is.finite(d$assi) && is.finite(d$ratio) && d$assi >= 0.25 && d$ratio >= 0.36)
                band <- sprintf(txt("subscales", "detect_simple"), band)
            band
        },

        # ---------------------------------------------------------------------
        # Applied interpretation.
        # ES: Interpretación aplicada.
        # ---------------------------------------------------------------------
        .interpret = function(lang, txt, st, per, items_eval, between, detect, detect_aisp, ari, c_bound) {
            parts <- character(0)
            f2 <- function(x) .mk_fmt_num(x, 2)
            hs <- vapply(per, function(p) .mk_clean_num(p$h), numeric(1))
            if (any(is.finite(hs))) {
                low <- st$labels[is.finite(hs) & hs < c_bound]
                if (length(low) == 0) {
                    parts <- c(parts, sprintf(txt("subscales", "interp_scales_ok"), f2(c_bound),
                                              f2(min(hs, na.rm = TRUE)), f2(max(hs, na.rm = TRUE))))
                } else {
                    parts <- c(parts, sprintf(txt("subscales", "interp_scales_low"), f2(c_bound), length(low),
                                              paste(low, collapse = ", ")))
                    private$.addKey("warnings", sprintf(txt("subscales", "key_scales_low"), length(low),
                                                        paste(low, collapse = ", ")))
                }
                private$.addKey("findings", sprintf(txt("subscales", "key_scales"), f2(min(hs, na.rm = TRUE)),
                                                    f2(max(hs, na.rm = TRUE))))
                # One sentence per subscale: H and its strength, the weakest
                # item and, when computed, the reliability.
                # ES: Una frase por subescala: H y su fuerza, el ítem más
                # débil y, si se calculó, la fiabilidad.
                for (p in per) {
                    if (!is.finite(.mk_clean_num(p$h))) next
                    line <- sprintf(txt("subscales", "interp_subscale"), p$label, as.integer(p$n_items), f2(p$h),
                                    .mk_h_label(lang, p$h), p$min_item, f2(p$min_hi))
                    if (is.finite(.mk_clean_num(p$ms)))
                        line <- paste(line, sprintf(txt("subscales", "interp_subscale_ms"), f2(p$ms)))
                    parts <- c(parts, line)
                }
            }
            if (length(items_eval$low) > 0) {
                parts <- c(parts, sprintf(txt("subscales", "interp_items_low"), f2(c_bound), length(items_eval$low),
                                          paste(items_eval$low, collapse = ", ")))
                private$.addKey("warnings", sprintf(txt("subscales", "key_items_low"), length(items_eval$low)))
            }
            if (length(items_eval$other) > 0) {
                parts <- c(parts, paste(sprintf(txt("subscales", "interp_items_other"), length(items_eval$other),
                                                paste(items_eval$other, collapse = ", ")),
                                        paste(items_eval$moves, collapse = " ")))
                private$.addKey("warnings", sprintf(txt("subscales", "key_items_other"), length(items_eval$other)))
            }
            if (length(items_eval$negative) > 0) {
                parts <- c(parts, sprintf(txt("subscales", "interp_items_negative"), length(items_eval$negative),
                                          paste(items_eval$negative, collapse = ", ")))
                private$.addKey("uncertain", sprintf(txt("subscales", "key_items_negative"),
                                                     paste(items_eval$negative, collapse = ", ")))
            }
            if (length(items_eval$low) == 0 && length(items_eval$other) == 0)
                parts <- c(parts, sprintf(txt("subscales", "interp_items_ok"), f2(c_bound)))

            off <- between[row(between) != col(between)]
            if (isTRUE(self$options$showBetween) && any(is.finite(off)) && any(is.finite(diag(between))))
                parts <- c(parts, sprintf(txt("subscales", "interp_between"), f2(min(off, na.rm = TRUE)),
                                          f2(max(off, na.rm = TRUE)), f2(min(diag(between), na.rm = TRUE)),
                                          f2(max(diag(between), na.rm = TRUE))))

            if (isTRUE(self$options$showMono)) {
                sig <- vapply(per, function(p) if (is.na(p$mono_sig)) 0L else p$mono_sig, integer(1))
                if (sum(sig) > 0) {
                    parts <- c(parts, sprintf(txt("subscales", "interp_mono"), as.integer(sum(sig)),
                                              paste(st$labels[sig > 0], collapse = ", ")))
                    private$.addKey("warnings", sprintf(txt("subscales", "key_mono"), as.integer(sum(sig))))
                } else {
                    parts <- c(parts, txt("subscales", "interp_mono_ok"))
                }
            }

            if (!is.null(detect)) {
                parts <- c(parts, paste(sprintf(txt("subscales", "interp_detect"), .mk_fmt_num(detect$detect, 1),
                                                detect$reading, f2(detect$assi), f2(detect$ratio)),
                                        txt("subscales", "interp_detect_bands")))
                if (is.finite(.mk_clean_num(detect$detect)) && detect$detect < 20)
                    parts <- c(parts, txt("subscales", "interp_detect_low"))
                if (length(items_eval$negative) > 0)
                    parts <- c(parts, txt("subscales", "interp_detect_negative"))
                private$.addKey("findings", sprintf(txt("subscales", "key_detect"), .mk_fmt_num(detect$detect, 1),
                                                    detect$reading))
                if (!is.null(detect_aisp))
                    parts <- c(parts, sprintf(txt("subscales", "interp_detect_aisp"), .mk_fmt_num(detect_aisp$detect, 1)))
            }
            if (is.finite(ari))
                parts <- c(parts, sprintf(txt("subscales", "interp_aisp"), f2(ari)))
            parts <- c(parts, txt("subscales", "interp_next"))
            self$results$interpretation$setContent(.mk_interpretation(lang, parts))
        },

        # ---------------------------------------------------------------------
        # Reproducibility record.
        # ES: Registro de reproducibilidad.
        # ---------------------------------------------------------------------
        .fillRepro = function(lang, prep, st, c_bound, level) {
            opts <- self$options
            code <- .mk_r_prep_code(prep, opts, st$all)
            for (k in seq_along(st$labels)) {
                sub <- paste0("X[, ", .mk_r_vector(st$items[[k]]), "]")
                code <- c(code, paste0("# ", st$labels[k]),
                          .mk_r_call("coefH", sub, list(se = TRUE, ci = if (isTRUE(opts$ci)) level,
                                                        type.ci = if (isTRUE(opts$ci)) opts$typeCI)))
                if (isTRUE(opts$showReliability))
                    code <- c(code, .mk_r_call("check.reliability", sub, list(MS = TRUE, alpha = FALSE,
                                                                             lambda.2 = FALSE, LCRC = FALSE)))
                if (isTRUE(opts$showMono))
                    code <- c(code, paste0("summary(check.monotonicity(", sub, "))"))
                if (isTRUE(opts$showIIO) && length(st$items[[k]]) >= 3)
                    code <- c(code, paste0("summary(check.iio(", sub, "))"))
            }
            if (isTRUE(opts$showAisp))
                code <- c(code, "# All the items", .mk_r_call("aisp", "X", list(lowerbound = c_bound)))
            code <- c(code, .mk_text(lang, "subscales", "repro_own"))
            seeds <- if (!is.null(prep$completed)) sprintf(lang$tr("Two-way imputation seed: %d."),
                                                          as.integer(opts$twowaySeed)) else character(0)
            repro <- .mk_repro_block(lang, code, seeds)
            self$results$reproducibility$setContent(repro$html)
            self$results$reproducibilityCode$setContent(repro$code)
        },

        # ---------------------------------------------------------------------
        # Heat map: items in rows, subscales in columns, the cell of the
        # item's own subscale outlined, so a misplaced item stands out.
        # ES: Mapa de calor: ítems en filas, subescalas en columnas, con la
        # celda de la subescala propia del ítem recuadrada.
        # ---------------------------------------------------------------------
        .plotCrossHi = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$data) || nrow(state$data) == 0)
                return(FALSE)
            df <- state$data
            df$item <- factor(df$item, levels = rev(state$items))
            df$subscale <- factor(df$subscale, levels = state$labels)
            plot <- ggplot2::ggplot(df, ggplot2::aes(x = subscale, y = item, fill = h)) +
                ggplot2::geom_tile(color = "white", linewidth = 0.4) +
                ggplot2::geom_tile(data = df[df$own, , drop = FALSE], fill = NA, color = "grey20", linewidth = 0.9)
            if (isTRUE(self$options$plotValueLabels))
                plot <- plot + ggplot2::geom_text(ggplot2::aes(label = ifelse(is.na(h), "", formatC(h, format = "f", digits = 2))),
                                                  size = 2.8)
            plot <- plot + ggplot2::labs(x = NULL, y = NULL, fill = state$legend) +
                ggtheme + .mk_plot_theme(self$options) +
                ggplot2::scale_fill_gradient2(low = "#D7191C", mid = "white", high = "#2C7BB6", midpoint = 0,
                                              limits = c(-1, 1), breaks = c(-1, -0.5, 0, 0.5, 1), na.value = "grey92") +
                .mk_colourbar(self$options)
            print(plot)
            TRUE
        }
    )
)
