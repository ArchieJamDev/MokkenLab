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
# Text repository.
# ES: Repositorio de textos.
#
# Every user-facing report string that is assembled at runtime lives here,
# keyed by (section, key), written in English inside jamovi's `.()` so the
# jamovi compiler extracts it into the same catalog as the interface text
# (jamovi/i18n/es.po; `jmvtools::i18nUpdate("es")` adds new strings). Report
# text follows jamovi's own language, like every other analysis (jamovi
# audit, 2026-11-05). Adding a language needs only one more .po file.
#
# .mk_text_table() takes the translator of the current run (`.`, see
# .mk_lang() in shared-helpers.R) and returns the translated table; it is
# built once per run and kept in `lang`.
#
# ES: Todo texto del informe que se arma en tiempo de ejecución vive aquí,
# indexado por (sección, clave), escrito en inglés dentro de `.()` de jamovi
# para que el compilador de jamovi lo extraiga al mismo catálogo que el
# texto de la interfaz (jamovi/i18n/es.po; `jmvtools::i18nUpdate("es")`
# agrega los textos nuevos). El texto del informe sigue el idioma de jamovi,
# como en cualquier otro análisis (auditoría de jamovi, 2026-11-05). Agregar
# un idioma solo requiere otro archivo .po.
#
# .mk_text_table() recibe el traductor de la ejecución actual (`.`, ver
# .mk_lang() en shared-helpers.R) y devuelve la tabla traducida; se arma una
# vez por ejecución y se guarda en `lang`.
#
# Writing rule: every interpretation answers four questions (what happened,
# why, what it means, what the researcher should do now). Never write a
# bracketed reference number; append "see references" after an author-year
# mention (CODE_STYLE.md §21).
#
# ES: Regla de redacción: cada interpretación responde cuatro preguntas (qué
# ocurrió, por qué, qué significa, qué debe hacer ahora el investigador).
# Nunca escribir un número de referencia entre corchetes; agregar "see
# references" después de una mención autor-año (CODE_STYLE.md §21).
# -----------------------------------------------------------------------------

.mk_text_table <- function(.) list(

    common = list(
        no_data = .("No data are available."),
        too_few_items = .("Select at least two items. Scalability coefficients describe how consistently items order respondents, which needs at least one pair of items."),
        too_few_items_3 = .("Select at least three items. This check compares each item with the rest of the scale, which needs at least three items."),
        empty_item = .("The following items have fewer than two observed scores and cannot be analyzed: %s. Remove them from the analysis."),
        constant_item = .("The following items have zero variance in the cases analyzed (every respondent gave the same score): %s. A constant item cannot order respondents, so its scalability is undefined. Remove it from the analysis."),
        non_integer = .("The following items have non-integer scores: %s. Mokken scale analysis works with ordered item scores (0, 1, 2, ...). Check that these variables are item scores and not scale means or other derived values."),
        bad_range = .("The declared score range (%s to %s) does not contain every observed score (observed range %s to %s), or its lowest value is not below its highest. Correct the declared range, or use the range observed in the data."),
        twoway_failed = .("Two-way imputation could not complete the data: %s. Switch Missing values to listwise deletion, or review the missing-data pattern."),
        too_few_cases = .("Fewer than two cases remain after removing incomplete cases. Switch Missing values to two-way imputation, or review the missing-data pattern."),
        estimation_failed = .("MokkenLab could not compute the scalability coefficients: %s. This usually means an item has scores in only one category for every pair of items, or a variable that is not an item score was selected. Check the selected items and their scores."),
        warnings_title = .("Messages from MokkenLab"),
        interp_title = .("Applied interpretation"),
        plot_note_title = .("How to read this plot"),
        plot_facts_title = .("What this plot shows"),
        key_failed = .("%s: could not be computed, see the footnote of that table. Results that could not be computed are not evidence in favor of the scale."),
        not_computable = .("Not computable"),
        h_unscalable = .("unscalable (H < .30)"),
        h_weak = .("weak scale (.30 ≤ H < .40)"),
        h_moderate = .("moderate scale (.40 ≤ H < .50)"),
        h_strong = .("strong scale (H ≥ .50)")
    ),

    # Known mokken notices, rewritten in the report language.
    # ES: Avisos conocidos de mokken, reescritos en el idioma del informe.
    notices = list(
        varying_categories = .("Not every item uses the same number of score categories in these data. Either some categories were never chosen in this sample, or the items have different numbers of categories by design; in the latter case the total score cannot be used as an ordinal measurement (mokken notice)."),
        typez_wb = .("With nested data, mokken tests the coefficients with the Wald-based Z test; the original Z test was replaced by it."),
        typez_wb_testhi = .("Testing Hi against the lower bound needs the Wald-based Z test, so mokken replaced the original Z test by it.")
    ),

    key = list(
        title = .("Key findings"),
        intro = .("A one-line summary of the results below, each line naming the section it comes from. Read the sections for the details and the reasons."),
        h_findings = .("Findings"),
        h_uncertain = .("Points of uncertainty"),
        h_warnings = .("Warnings"),
        none_findings = .("No findings to report."),
        none_uncertain = .("No points of uncertainty were detected."),
        none_warnings = .("No warnings.")
    ),

    # Explanation of every decision shared across analyses or specific to
    # one. Each paragraph says what the choice does and when to pick an
    # alternative.
    # ES: Explicación de cada decisión común o propia de un análisis.
    # Cada párrafo dice qué hace la elección y cuándo conviene otra.
    # Headings are whole sentences with the value as a placeholder, so a
    # translation can adapt the colon and the full stop (jamovi audit,
    # 2026-11-13).
    # ES: Los encabezados son frases completas con el valor como marcador,
    # para que una traducción pueda adaptar los dos puntos y el punto final.
    choices = list(
        title = .("About your choices"),
        intro = .("Each decision below is explained for the option currently selected, with guidance on when an alternative would fit your data better."),
        h_na = .("Missing values: %s."),
        na_listwise = .("Listwise deletion keeps only respondents who answered every selected item, because mokken does not accept missing scores. It is appropriate when few cases are incomplete and missingness is unrelated to the trait. With many incomplete cases it wastes information and may bias the results; two-way imputation is then preferable."),
        na_twoway = .("Two-way imputation fills each missing score from the respondent's mean, the item's mean and the overall mean, plus a random error (van Ginkel et al., 2007; see references). In simulations it preserved scalability coefficients and item selection well when up to about 10%% of the scores were missing at random. MokkenLab produced %d completed data set(s) with seed %d; the same seed and data always reproduce the same imputation. With several sets, the main results come from the first and a table shows how much H varies between them."),
        h_range = .("Score range: %s."),
        range_observed = .("The lowest and highest scores observed in the data define the score range used to reverse negatively worded items and to bound imputed scores. If an extreme category was never chosen in this sample, declare the range instead, so reversal maps each score to its true mirror."),
        range_manual = .("The range you declared defines how negatively worded items are reversed (lowest + highest - score) and bounds imputed scores. Declare the range of the response format, for example 0 to 4 for a five-point item scored from 0."),
        h_neg = .("Negatively worded items: %s."),
        neg_body = .("These items were reversed before the analysis (lowest + highest - score, as mokken::recode()), so that a higher score means more of the attribute on every item. Unreversed negatively worded items produce negative scalability coefficients and break the scale."),
        h_ci = .("Confidence intervals: %s."),
        ci_WB = .("Wald-based intervals are the estimate plus and minus a normal quantile times the standard error, with standard errors from the marginal-modelling approach (Kuijpers et al., 2013; see references). They are symmetric and can exceed 1 for coefficients near the ceiling; then prefer range-preserving intervals."),
        ci_RP = .("Range-preserving intervals are built on the log(1 - H) scale and transformed back, so they never exceed 1 and are asymmetric near the ceiling (Koopman et al., 2021; see references). They are preferable for strong scales or small samples, where Wald-based intervals can cross 1."),
        h_z = .("Z test: %s."),
        z_Z = .("The original Z test (Mokken, 1971; see references) tests whether each coefficient is larger than zero. It cannot test against a lower bound such as .30 (the value %s you typed is used only by the other tests); choose the Wald-based or range-preserving test to check whether coefficients exceed a lower bound."),
        z_WB = .("The Wald-based test divides the difference between each coefficient and the lower bound %s by its standard error. A significant one-sided result means the coefficient is larger than the bound, which is stronger evidence than a point estimate above it (Koopman et al., 2022; see references)."),
        z_RP = .("The range-preserving test compares log(1 - H) with log(1 - %s), using a standard error on that scale, so it stays accurate near the ceiling (Koopman et al., 2021; see references). Prefer it to the Wald-based test for strong scales or small samples."),
        h_cluster = .("Nested data: %s."),
        cluster_body = .("Respondents are nested in the clusters of this variable. The coefficients are estimated as usual, but their standard errors, intervals and tests take the dependence between respondents of the same cluster into account (Koopman et al., 2020, 2022; see references). Ignoring nesting makes standard errors too small and tests too liberal."),
        h_search = .("Search procedure: %s."),
        search_normal = .("Mokken's procedure starts the first scale with the pair of items with the highest Hij, then adds, one at a time, the item that most increases H, as long as the item's Hi stays at or above c and its scalability is significant. When no item can be added it starts a second scale with the remaining items, and so on. It is fast and transparent, but greedy: an early choice cannot be undone, so it may miss the best partition."),
        search_ga = .("The genetic algorithm searches many candidate partitions at once, recombining and mutating them across generations, and keeps the partition with the largest scales that meet the criteria (Straat et al., 2013; see references). It is less likely than Mokken's procedure to get trapped by an early choice, at the price of computing time and some randomness; the seed makes the result reproducible. Compare both: agreement strengthens the conclusion."),
        h_lb = .("Lower bound c: %s."),
        lb_single = .("Every item admitted to a scale must have Hi of at least c (and the scale H of at least c). The usual value is .30, Mokken's minimum for a scale; higher values give fewer, stronger and shorter scales."),
        lb_sequence = .("Running the selection for a sequence of c values, rather than one, shows how the partition changes as the criterion tightens. This is the exploration recommended by Hemker et al. (1995; see references) and by the tutorial of Sijtsma and van der Ark (2017; see references), because one c value can hide whether the items measure one attribute or several."),
        testhi_false = .("Items are admitted when their point estimate Hi reaches c and Hi is significantly larger than zero. This is Mokken's original rule."),
        testhi_true = .("Items are admitted only when Hi is significantly larger than c, not just when its point estimate reaches c (Koopman et al., 2022; see references). This is stricter and protects against admitting items whose Hi exceeds c only by sampling error, especially in small samples."),
        h_start = .("Start set."),
        start_body = .("The first scale starts from the items you chose instead of from the pair with the highest Hij. Use it to build a scale around items that define the attribute theoretically, and check that the result does not depend on that choice by running the selection without a start set."),
        h_weigh = .("Group proportions: %s."),
        weigh_true = .("The item-score proportions of each subject are weighted by the number of raters, so subjects rated by many raters count more. This is mokken's current default, which corrects a bias of averaged proportions when group sizes differ (Koopman et al., 2022; see references)."),
        weigh_false = .("The item-score proportions of each subject are averaged, so every subject counts equally whatever its number of raters. This reproduces the original estimator of Snijders (2001) and Koopman et al. (2020); with unequal group sizes the weighted version is preferred."),
        h_minsize = .("Minimum rest-score group size: %s."),
        minsize_body = .("Respondents are grouped by their rest score (total score without the item checked), and adjacent rest scores are merged until each group has at least this many respondents. Larger groups give more stable proportions but fewer points on each curve. mokken's default grows with the sample: N/10 from 500 respondents, N/5 from 250, and max(N/3, 50) below 250."),
        h_minvi = .("Minimum violation."),
        minvi_body = .("A decrease of the response function smaller than this value is ignored as negligible; larger ones are counted and tested. The default .03 follows Molenaar and Sijtsma (2000; see references). Lowering it makes the check more sensitive and flags more, mostly trivial, violations."),
        h_iio_method = .("Invariant item ordering method: %s."),
        iio_MIIO = .("Manifest invariant item ordering (MIIO) compares the mean scores of every pair of items in each rest-score group: if item A is easier than item B for the whole sample, its mean should be higher in every group (Ligtvoet et al., 2010; see references). It is the standard method for polytomous items."),
        iio_MSCPM = .("The manifest scale cumulative probability model (MSCPM) compares the item step response functions instead of the item means, so it checks a stronger property: that every item step keeps its order (Ligtvoet et al., 2011; see references). Use it when you need the ordering at the level of response categories."),
        iio_IT = .("Increasingness in transposition (IT) checks the ordering through the joint distribution of each pair of items (Ligtvoet et al., 2011; see references). It is the most demanding property and needs large samples."),
        h_iio_order = .("Item order."),
        order_estimated = .("The item order is estimated from the item means in this sample, which is the usual choice when no ordering is hypothesized."),
        order_listed = .("The item order is fixed as the order of the item list, as a hypothesis to test (for example, items designed from easy to hard). Items listed first are expected to be the most popular."),
        order_clusters = .("Consecutive items form clusters with a tied position in the order, and the analysis checks the ordering between clusters as well as between items, as in the clustered-item analysis of the TROG data (Koopman & Braeken). Use it when items come in blocks that share a stimulus or difficulty level."),
        order_custom = .("The order codes you typed fix the position of each item; equal codes form clusters of tied items. Use it to test a hypothesized order that is not the list order."),
        h_ca = .("Conditional association."),
        ca_body = .("Local independence is checked through three special cases of conditional association (Holland & Rosenbaum, 1986; see references): covariances between items must not be negative conditional on sum scores of other items. The worst offending item is removed and the check repeated, until no item is flagged (Straat et al., 2016; see references).")
    ),

    # How to read each plot (shown under the plot), and the sentences that
    # say what this particular plot shows.
    # ES: Cómo leer cada gráfico (bajo el gráfico) y las frases que dicen qué
    # muestra este gráfico en particular.
    plot_read = list(
        hi = .("Each point is the Hi of one item, ordered from lowest to highest, with its confidence interval when intervals are shown. The dashed line marks the lower bound and the shaded zone below it holds the items that do not reach the criterion. Highlighted points, when the colour option is on, are the items whose Hi is significantly above the tested value."),
        hij = .("Each cell is the scalability Hij of one pair of items; the colour scale goes from negative to high values. Read the map by rows: an item whose row has many pale or negative cells shares little with the rest and is the first one to review. The diagonal is empty because an item is not paired with itself."),
        group = .("Each colour is one group and each point the Hi of an item in that group. Points of an item that lie close together mean the item scales alike in every group; points far apart mean the item works differently across groups, a possible sign of differential item functioning that deserves a closer look."),
        errors = .("The histogram shows how many respondents have each number of Guttman errors; the vertical lines are Tukey's fence and the skew-adjusted fence. A long right tail is normal for error counts. Respondents to the right of the skew-adjusted fence are the clearest outliers; a small separate cluster there suggests a distinct group of aberrant patterns."),
        fit = .("One panel per person-fit statistic, with the two fences as vertical lines. For Gnormed and U3 misfit lies to the right, for Ht to the left. Most respondents gather near the Guttman end; the respondents beyond the skew-adjusted fence are those whose patterns stand apart."),
        norms = .("The curve gives the percentile rank of each total score, with its confidence band. A steep stretch means small score differences move respondents a lot in the ranking; a wide band means the percentile rank is imprecise there, usually at the extremes where few respondents score."),
        scale = .("Each point is the Hi of an item within the scale the automated selection assigned it to, coloured by scale, with its confidence interval. The dashed line is the lower bound c. Items close to the line are the weakest members of their scale; items listed under the plot did not join any scale."),
        sequence = .("Each column is a lower bound c and each cell the scale of an item at that bound. Items that become unscalable as c rises are the weak ones. One scale that loses items as c rises suggests one attribute; one scale that splits into several suggests related but distinct attributes (Hemker et al., 1995; see references)."),
        boot = .("Each cell is the proportion of bootstrap samples in which the two items fall in the same scale. Values near 1 or 0 are stable groupings; values in the middle mark item pairs whose grouping depends on the sample, so their assignment should be reported as uncertain."),
        level = .("For each item, the within-rater scalability (HWi) and the between-rater scalability (HBi), with their intervals when shown. HBi is usually lower than HWi. The closer the two points of an item are, the more the item orders the subjects rather than each rater's own tendency; an HBi near zero means raters do not agree on that item."),
        mono = .("Each panel is the response function of one item: its mean score, or its item-step probabilities, across rest-score groups. Under monotone homogeneity the curve never goes down. Small dips within the confidence band are sampling noise; a clear and sustained fall is a violation."),
        iio = .("Each panel is a pair of items: their mean scores along the rest score. Under invariant item ordering the curves keep the same order everywhere; curves that cross clearly, beyond their confidence bands, show a pair whose order depends on the level of the attribute."),
        rest = .("Each panel is a pair of items compared with the rest-score method: their mean scores along the rest score. Under invariant item ordering the curves do not cross; a clear crossing, beyond the confidence bands, is a violation for that pair."),
        pmat = .("Each panel shows one item step: its joint proportions with the other item steps, ordered from least to most popular. Under double monotonicity the P(++) curves rise and the P(--) curves fall from left to right, and the curves of different steps keep their order; a curve that breaks this pattern points to a violation."),
        crit = .("One bar per item and check: its Crit statistic, with the bands for doubtful (40 to 80) and serious (above 80) violations. Outlined bars have at least one significant violation. Items with long bars in several checks are the first to revise or remove, one at a time."),
        cross = .("Rows are items and columns subscales; each cell is the Hi of the item with the items of that subscale, and the outlined cell is the item's own subscale. A row whose highest value is not the outlined cell flags an item that scales better with another subscale; a row with low values everywhere flags an item that scales with none.")
    ),

    plots = list(
        hi_low = .("In this plot %d of %d items fall in the shaded zone (%s); the weakest is %s (Hi = %s)."),
        hi_ok = .("In this plot every item lies above the dashed line; the weakest is %s (Hi = %s)."),
        hi_sig = .("%d item(s) have a Hi significantly above the tested value."),
        hij_neg = .("%d pair(s) have a negative Hij; the lowest is %s (%s)."),
        hij_min = .("No pair has a negative Hij; the lowest is %s (%s)."),
        group_gap = .("The largest difference between groups is for %s, whose Hi goes from %s to %s."),
        errors_n = .("Respondents to the right of the skew-adjusted fence: %s."),
        fit_n = .("Respondents beyond the skew-adjusted fence: %s."),
        norms_fact = .("A total score of about %s sits at the median; the band is widest at score %s (percentile rank from %s to %s)."),
        scale_fact = .("%d scale(s); the weakest member is %s in scale %s (Hi = %s)."),
        sequence_fact = .("At c = %s the items form %d scale(s) with %d unscalable item(s); at c = %s, %d scale(s) with %d unscalable item(s)."),
        boot_fact = .("%d of %d item pairs fall between .20 and .80, the zone of unstable grouping."),
        level_fact = .("The lowest between-rater scalability is for %s (HBi = %s, against HWi = %s)."),
        check_serious = .("Items with serious violations (Crit above 80): %s."),
        check_doubtful = .("Items with doubtful violations (Crit from 40 to 80): %s."),
        check_none = .("No item shows a serious or doubtful violation in this check."),
        check_subset = .("The plot shows %d of the %d items; choose the items to plot to see the others."),
        crit_top = .("The highest Crit is for %s in %s (%s)."),
        cross_moves = .("Items whose highest value lies outside their own subscale: %s."),
        cross_ok = .("Every item has its highest value in its own subscale.")
    ),

    guide_titles = list(
        scale = .("How to read scalability"), hij = .("How to read item pairs"), reliability = .("How to read reliability"),
        errors = .("How to read Guttman errors"), bounds = .("How to read correlation bounds"),
        norms = .("How to read norm statistics"), aisp = .("How the automated item selection works"),
        sequence = .("How to read the sequence of lower bounds"), mono = .("How to read monotonicity"),
        iio = .("How to read invariant item ordering"), rest = .("How to read the rest-score method"),
        pmat = .("How to read the P-matrix method"), ca = .("How to read conditional association"),
        ml = .("How to read two-level scalability"),
        boot = .("How to read bootstrap stability"),
        fit = .("How to read person fit"),
        sub_scales = .("How to read the subscale table"),
        sub_cross = .("How to read item scalability with each subscale"),
        sub_between = .("How to read scalability between subscales"),
        sub_detect = .("How to read confirmatory DETECT"),
        sub_aisp = .("How to read the comparison with automated item selection")
    ),

    # Teaching blocks shown before each table (option "How to read each
    # table"). Each item answers: what it measures, how it works, what
    # values to expect, and the most common misreading.
    # ES: Bloques didácticos antes de cada tabla. Cada punto responde: qué
    # mide, cómo funciona, qué valores esperar y la lectura errónea más
    # común.
    guide = list(
        fit = c(
            .("What person fit measures: whether a respondent's pattern of answers agrees with the ordering of the item steps shared by the rest of the sample. A respondent who passes difficult steps while failing easy ones produces a pattern the scale did not expect."),
            .("Gnormed divides the respondent's Guttman errors by the most errors possible with the same total score, so respondents with different totals are comparable; 0 is a perfect Guttman pattern and 1 the reversed pattern. U3 makes the same comparison on the log-odds scale of the item-step popularities, which weighs an error on a very easy or very difficult step more heavily."),
            .("Ht, for dichotomous items only, is the scalability coefficient of the respondent with all the other respondents, the person counterpart of Hi: values near 1 mean the respondent's pattern is consistent with everyone else's; values near or below 0 mean it runs against them."),
            .("The fences mark the patterns that stand apart in this sample. Person-fit statistics are usually skewed, so the skew-adjusted fence is the better guide; Tukey's fence flags more respondents and is a looser screen."),
            .("Common misreading: a flagged respondent is not an invalid case to delete. Person fit tells you that a pattern is unusual, not why. Inspect the patterns, compare the results with and without them, and report what you did (Meijer & Sijtsma, 2001; see references).")
        ),
        sub_scales = c(
            .("Each row is one subscale analysed on its own, as if you had run Mokken Scale Analysis with only its items: H for the subscale, its standard error and interval, the lowest Hi of its items and, when requested, the Molenaar-Sijtsma reliability, monotonicity and invariant item ordering."),
            .("Mokken's criteria apply within each subscale: H of at least .30 for a weak scale, .40 for a moderate one and .50 for a strong one, with every Hi at or above the lower bound c. A subscale below c should not be summed into one score."),
            .("The lowest Hi points to the weakest item of each subscale; the table of item scalability with each subscale shows whether that item belongs elsewhere."),
            .("Common misreading: good subscales do not confirm the theory by themselves. Each subscale can scale well while the items would also scale as one set; the structure checks below test whether the subscales are distinct.")
        ),
        sub_cross = c(
            .("Each cell is the scalability of one item with the items of one subscale (itself excluded). The cell of the item's own subscale is its Hi within that subscale; the other cells show how well the item would scale if it were moved there."),
            .("An item fits its assignment when its own cell is the highest of its row and reaches c. If another subscale reaches c and is higher, the item may be misassigned or tap content shared by two subscales."),
            .("A negative value in the item's own cell means the item orders respondents against the rest of its subscale; the most common cause is a negatively worded item that was not declared as such."),
            .("Common misreading: moving every item to its highest cell is not a validation. Decide on content first, change one item at a time and confirm the new structure in new data.")
        ),
        sub_between = c(
            .("On the diagonal: H of each subscale. Off the diagonal: the scalability of the item pairs formed by one item of each subscale, a measure of how strongly two subscales are related in Mokken's metric."),
            .("Distinct subscales show off-diagonal values clearly below the diagonal. When an off-diagonal value approaches the diagonal, the two subscales behave as one scale and their separate scores add little."),
            .("Common misreading: low values between subscales do not mean the attributes are unrelated; scalability depends on the item popularities as well as on the strength of the relation.")
        ),
        sub_detect = c(
            .("Confirmatory DETECT asks how well your partition separates the items: within a subscale the conditional covariances given the rest of the items should be positive, and between subscales negative. DETECT is 100 times their mean, counted positively within and negatively between subscales (Zhang & Stout, 1999; see references)."),
            .("Usual reading: below 20 essentially unidimensional, 20 to 40 weak, 40 to 100 moderate and above 100 strong multidimensionality (Roussos & Ozbek, 2006; see references). ASSI is the share of item pairs whose sign agrees with the partition and RATIO compares DETECT with its maximum; ASSI of at least .25 together with RATIO of at least .36 suggests approximate simple structure (Jang & Roussos, 2007; see references)."),
            .("Compare the theoretical partition with that of the automated item selection: a clearly larger DETECT for one of them means it captures the multidimensionality better."),
            .("Common misreading: a low DETECT does not invalidate distinct subscales. It means the conditional covariances between subscales are small compared with those within them, which happens with one dominant attribute but also with correlated subscales; read it together with the scalability between subscales before choosing between subscale scores and a total score.")
        ),
        sub_aisp = c(
            .("The automated item selection groups all the items into Mokken scales without knowing your subscales. Each row shows the item's theoretical subscale and the scale AISP assigned it to; unscalable items are listed apart."),
            .("The adjusted Rand index summarises the agreement between both partitions: 1 means identical groupings, about 0 the agreement expected by chance; it does not depend on how the scales are numbered (Hubert & Arabie, 1985; see references)."),
            .("Common misreading: AISP is not the true structure. It looks for scales that satisfy the criterion one at a time, so it can join two related subscales into one or split a broad one; disagreement is a prompt to examine content, not a verdict against the theory.")
        ),
        scale = c(
            .("What H measures: how well the items order respondents in the same way. Think of a Guttman scale: if items are ordered from easiest to hardest, a respondent who endorses a hard item should also endorse every easier one. Each time this fails is a Guttman error."),
            .("How it works: H = 1 - (observed Guttman errors / Guttman errors expected if the items were unrelated). H = 1 means no errors at all (a perfect Guttman scale); H = 0 means as many errors as pure chance; negative values mean more errors than chance."),
            .("Hi is the same idea for one item against all the others, and H for the whole set. Mokken's criteria: every Hi and H at least .30; .30-.40 weak, .40-.50 moderate, .50 or more strong. These are conventions, not laws: always read them with their confidence intervals."),
            .("Standard errors show how much H would vary from sample to sample. The z test tells you whether a coefficient is reliably above the lower bound, which is stronger evidence than a point estimate that happens to exceed .30."),
            .("Common misreading: H is not a reliability coefficient and not a correlation. A long scale can be very reliable (high alpha) and still have weak scalability, because reliability rewards the number of items while H measures how consistently they order people.")
        ),
        hij = c(
            .("Hij is the scalability of one pair of items: the Guttman errors of that pair relative to those expected by chance. Under the model every Hij is non-negative in the population; in a sample, small negative estimates can arise by chance, so judge their size and uncertainty."),
            .("Read the matrix by rows: an item whose row has many low or negative values is the one that does not fit. A single negative Hij is usually the trace of an item that still needs reversing."),
            .("Common misreading: a few Hij below .30 are not a problem by themselves; the .30 criterion applies to Hi and H. What matters at the pair level is the sign.")
        ),
        reliability = c(
            .("Reliability is the proportion of total-score variance that is not measurement error: how consistently the sum score would rank respondents if the test were repeated."),
            .("MS (Molenaar-Sijtsma) is the reliability estimate native to Mokken scale analysis: it uses the estimated item-step response functions and is less biased than alpha when invariant item ordering holds. Lambda-2 and alpha are lower bounds to reliability; lambda-2 is never smaller than alpha. LCRC estimates reliability from a latent class model and is usually the least biased when its assumptions hold."),
            .("Values of about .80 or more are usually expected for research on groups, and .90 or more for decisions about individuals."),
            .("The item-rest correlation is the correlation of each item with the sum of the other items. A low value marks an item that contributes little to the total score.")
        ),
        errors = c(
            .("A respondent's Guttman errors (G+) count the pairs of item steps they answered in the unexpected order: passing a step that most people fail while failing a step that most people pass. Respondents with many errors answer inconsistently with the item ordering of the rest of the sample."),
            .("O+ counts how many of the respondent's item-score combinations are rare in the sample. Both are person-fit statistics: they assess the respondent, not the item."),
            .("The fences are outlier thresholds. Tukey's fence (U1) assumes a roughly symmetric distribution; error counts are usually skewed, so the medcouple-adjusted fence (U2) is the better guide."),
            .("Common misreading: an outlier is a signal to inspect, not a reason to delete. Unusual patterns can come from careless responding, but also from respondents for whom the attribute works differently, and removing them changes what the scale means.")
        ),
        bounds = c(
            .("Ellis (2014) showed that, if dichotomous items measure one attribute with monotone response functions, the correlation of any two items cannot be arbitrarily small or large: it must lie between bounds computed from their associations with the other items."),
            .("A correlation outside its bounds is evidence against one monotone latent variable for that pair, even when the scalability coefficients look acceptable."),
            .("L2 and U1 are the conservative bounds: only crossing them is a clear violation. L1 and U2 are lenient: crossing only them is a possible violation that deserves a second look.")
        ),
        norms = c(
            .("Norms translate a total score into a position in a reference population: a standard score (z), a stanine (nine bands of the normal distribution) or a percentile rank (percentage of the norm group scoring lower, counting half of those with the same score)."),
            .("Norms are estimates from a sample, so they have standard errors too (Oosterhuis et al., 2017; see references). Wide intervals mean the norm sample is too small for precise decisions at that score."),
            .("Use these norms only if this sample represents the population you want to compare people with; otherwise they describe this sample only.")
        ),
        aisp = c(
            .("Automated item selection answers a question that comes before evaluating a scale: which of these items belong together in one or more Mokken scales? It is an exploratory tool, comparable in purpose to exploratory factor analysis but built on scalability instead of correlations."),
            .("Step 1: the pair of items with the highest significant Hij starts the first scale. Step 2: the item that most increases H is added, if its Hi with the selected items is at least the lower bound c and significant. Step 3: step 2 repeats until no item qualifies. Step 4: the remaining items start a second scale, and so on. Items that never qualify are unscalable (scale 0)."),
            .("Scale numbers are labels in order of formation, not quality: scale 1 is simply the first one built, usually the largest."),
            .("Common misreading: a selected scale is not yet a validated scale. The selection only guarantees scalability; monotonicity, invariant item ordering and the theoretical coherence of the items still have to be checked.")
        ),
        sequence = c(
            .("Each column shows the partition obtained with one lower bound c; each cell is the scale an item joins (0 = unscalable)."),
            .("Pattern of one attribute: at low c all items form one scale, and as c rises items leave that scale one by one and become unscalable, but no second scale appears."),
            .("Pattern of several attributes: as c rises, the single scale splits into two or more scales that keep their items over a range of c values. Stable groupings across neighbouring c values are the ones to interpret."),
            .("Choose the c at which the partition is stable and theoretically interpretable, usually between .30 and .45, and justify it in the report.")
        ),
        mono = c(
            .("Monotonicity means that the probability of a higher item score never decreases as the attribute increases. It is the core assumption of Mokken's models: without it, a higher total score would not mean more of the attribute."),
            .("The attribute is unobserved, so it is replaced by the rest score: the total score on the other items. Respondents are grouped by rest score and, for each item step, the proportion P(X ≥ k) is compared across groups. Every decrease larger than the minimum violation (#vi) is tested; #zsig counts the significant ones."),
            .("Crit combines all the violation statistics into one value (Molenaar & Sijtsma, 2000): below 40 no serious violation, 40 to 80 doubtful, above 80 a serious violation. It is a heuristic, not a test."),
            .("In the plot, curves should rise from left to right. Small dips within the confidence band are sampling noise; a clear, sustained fall is a real violation."),
            .("With Items to plot empty, the plot shows the first 12 items; move items there to choose others.")
        ),
        iio = c(
            .("Invariant item ordering (IIO) means that the items are ordered by difficulty in the same way for every respondent, whatever their attribute level. It is needed when you interpret the item order itself, for example in developmental or hierarchical scales, or when you compare people on individual items."),
            .("MIIO checks it pair by pair: within each rest-score group, the easier item must have the higher mean. Items with too many violations are removed one by one (backward selection) until the remaining set has an invariant order."),
            .("HT summarizes how accurately the remaining items are ordered: below .30 the order is too inaccurate to use, .30 to .40 weak, .40 to .50 medium, .50 or more high (Ligtvoet et al., 2010). Report HT only after the backward selection has removed violating items."),
            .("Common misreading: a scale can be perfectly usable without IIO. To order respondents by the total score, what matters is the monotone homogeneity model (one attribute, local independence and monotonicity); IIO is an additional requirement only when the order of the items itself is interpreted."),
            .("With Items to plot empty, the plot shows the pairs among the first six items; move items there to choose others.")
        ),
        rest = c(
            .("The rest-score method checks nonintersection of the item step response functions, which the double monotonicity model requires: for any two items, the curves of their item steps must not cross."),
            .("For every pair of items, respondents are grouped by the rest score on the remaining items, and the order of the two items' step proportions is compared across groups. A reversal larger than the minimum violation is counted and tested, and crit summarizes the evidence as for monotonicity."),
            .("In the plot, the two curves of each pair should run side by side without crossing."),
            .("With Items to plot empty, the plot shows the pairs among the first six items; move items there to choose others.")
        ),
        pmat = c(
            .("The P-matrix method checks nonintersection with two matrices: P(++) holds the proportion of respondents passing each pair of item steps, and P(--) the proportion failing both."),
            .("Under the double monotonicity model, when the columns are ordered from the least to the most popular item step, every row of P(++) must increase and every row of P(--) must decrease. A reversal is a violation."),
            .("In the plot, each line is one item step: lines of P(++) should only go up and lines of P(--) only go down."),
            .("With Items to plot empty, the plot shows the first 12 items; move items there to choose others.")
        ),
        ca = c(
            .("Local independence means that, once the attribute is taken into account, item responses are unrelated. Locally dependent items (for example, items sharing a stimulus or almost identical wording) inflate scalability and reliability."),
            .("Conditional association (CA) gives testable consequences of local independence. For each pair of items, covariances conditional on sum scores of other items are inspected: W1 and W3 flag positive local dependence and W2 negative local dependence, using outlier rules on these indices."),
            .("The procedure removes the item with the worst flags, then repeats the check on the remaining items, until none is flagged. Being stepwise, it does not guarantee the largest possible set without flagged items."),
            .("Removed items are candidates for local dependence, not automatically bad items: inspect their content before deleting them.")
        ),
        ml = c(
            .("In two-level data several raters score the same subject: students rate their teacher, nurses rate a patient, observers rate a classroom. The scale is meant to order the subjects, not the raters."),
            .("HW (within) is the ordinary scalability computed on each rater's own item scores: it tells whether every rater uses the items consistently. HB (between) uses item scores of different raters of the same subject: it tells whether the items order the subjects consistently across raters. For a scale that measures subjects, HB is the coefficient that matters most."),
            .("BW = HB / HW compares the two. Close to 1, raters agree almost as much with each other as with themselves; close to 0, the ordering exists within raters but not between them, and the subjects' scores depend on who rated them."),
            .("Standard errors take the nesting into account (Koopman et al., 2020; see references). Since HB is usually much smaller than HW, test whether HB is larger than zero before interpreting the scale as a measure of the subjects.")
        ),
        boot = c(
            .("A partition found in one sample may not replicate: automated item selection is greedy and capitalizes on chance, so borderline items can move with small changes in the data."),
            .("The bootstrap repeats the selection, with the same options, on many samples drawn with replacement from your respondents (whole clusters, with nested data), the way a new sample of the same population might look."),
            .("With its scale-mates: for each item, the average proportion of samples in which it falls in the same scale as each item it was grouped with. Same scale as found: the proportion of samples in which its set of scale-mates is exactly the one found. Unscalable: how often it was left out."),
            .("There is no agreed cut-off. Values near 1 mean the grouping hardly depends on the sample; items that change scale in a large share of samples should be interpreted, and reported, as uncertain. Bootstrap stability is not replication: confirm the partition in new data.")
        )
    ),

    ml = list(
        intro = c(
            .("Two-level Mokken scale analysis evaluates a scale whose items are scored by several raters per subject, such as students rating their teacher (Snijders, 2001; Crisan et al., 2016; see references)."),
            .("It splits scalability into a within-rater part (HW), a between-rater part (HB) and their ratio (BW). Select the variable that identifies the rated subject, then the items.")
        ),
        too_few_subjects = .("The subject variable has fewer than two subjects. Two-level scalability compares raters of different subjects; select the variable that identifies the rated person or object."),
        failed = .("MokkenLab could not compute the two-level coefficients: %s. Check that each subject has several raters and that the items vary within subjects."),
        key_z_failed = .("Z tests (two-level scalability): the tests could not be computed: %s."),
        single_rater = .("%d subject(s) have a single rater; they contribute nothing to between-rater coefficients."),
        design_note = .("Design: each row is a rater, and the subject variable identifies the person or object those raters scored (students rating their teacher, observers rating a classroom). A grouping such as sex, school grade or country is not a subject: the analysis runs, but HB and BW then have no meaning. To compare groups, use the grouping variable of Mokken Scale Analysis."),
        few_subjects = .("Only %d subjects. Between-rater coefficients describe how items order the subjects, so their precision depends mainly on the number of subjects, not of raters; with this few, read HB and BW as very imprecise and confirm that the subject variable is really the rated person or object."),
        key_few_subjects = .("Two-level design: only %d subjects; between-rater coefficients are very imprecise."),
        z_note = .("z: %2$s test of each coefficient against %1$s; p is one-sided. mokken does not test the ratio BW."),
        read_hw = .("Consistency of each rater's own item ordering"),
        read_hb = .("Consistency of the subjects' ordering across raters"),
        read_bw = .("Rater agreement relative to rater consistency"),
        icc_failed = .("Intraclass correlations could not be computed: %s."),
        icc_note = .("ICC: proportion of the variance that lies between subjects (Snijders & Bosker, 2012). The F test for the total score checks whether subjects differ at all."),
        key_icc = .("Intraclass correlations: ICC of the total score = %s."),
        weights_failed = .("The weights could not be computed: %s."),
        weights_ties = .("Not computable for this pair: two or more of its item steps are equally popular, and mokken 3.1.2 fails when it averages the weights over the tied orderings (an error inside MLweight, not a problem of your data). The other pairs are unaffected."),
        pairs_mismatch = .("mokken returned a number of item pairs that does not match the selected items, so the pairs cannot be labeled safely."),
        weights_note = .("Each cell is the weight of one score pattern of the item pair in two-level Guttman errors (Koopman et al., 2017): 0 for patterns consistent with the item-step ordering, larger for more serious errors. Ties in item-step popularity are averaged over the possible orderings."),
        interp_values = .("Within raters, H = %s; between raters, H = %s; their ratio BW = %s."),
        key_values = .("Two-level scalability: HW = %s, HB = %s, BW = %s."),
        interp_hb_zero = .("HB is zero or negative: the items do not order the subjects consistently across raters. The scale may still describe each rater's own perceptions (HW), but it does not measure differences between subjects. Review rater training, item wording, or whether the attribute is really a property of the subject."),
        key_hb_zero = .("Two-level scalability: HB is not positive; the scale does not order subjects across raters."),
        interp_hb_ci = .("HB is positive but its confidence interval includes zero, so this sample does not show that the items order subjects consistently across raters. More subjects (not only more raters per subject) would make HB more precise."),
        key_hb_ci = .("Two-level scalability: the interval of HB includes zero."),
        interp_hb_pos = .("HB is positive and its confidence interval excludes zero: the items order the subjects consistently across raters, which supports using the scale to compare subjects."),
        interp_bw = .("BW = %s: the closer to 1, the more raters of the same subject agree with each other relative to their own consistency; low values mean the subject's score depends substantially on who rated them, so average several raters per subject."),
        interp_items_hb = .("Items whose between-rater scalability is zero or negative (%d): %s. Raters do not agree on how these items order the subjects; they contribute little to measuring the subjects."),
        key_items_hb = .("Two-level item scalability: %d item(s) with non-positive HBi."),
        interp_next = .("Next step: report HW, HB and BW with their standard errors, the number of subjects and raters per subject, and check monotonicity in Model Assumptions with the subject as cluster variable.")
    ),

    check = list(
        intro = c(
            .("Scalability shows that items order respondents consistently; this analysis checks whether the assumptions behind using their total score hold (Sijtsma & Molenaar, 2002; Sijtsma & van der Ark, 2017; see references)."),
            .("The monotone homogeneity model (one attribute, local independence, monotonicity) justifies ordering respondents by their total score. The double monotonicity model adds nonintersecting item step response functions, which also justifies ordering the items in the same way for everyone (invariant item ordering)."),
            .("Check monotonicity first. Check invariant item ordering, nonintersection and local independence when your use of the scale needs them.")
        ),
        failed = .("The check could not be computed: %s."),
        verdict_none = .("No violations"),
        verdict_na = .("Not evaluable"),
        not_evaluable = .("%s: the check could not be evaluated for %d item(s): %s. This is not evidence that they satisfy the assumption; it usually means too few respondents in the rest-score groups. Lower the minimum group size or collect more data."),
        key_not_evaluable = .("%s: %d item(s) could not be evaluated."),
        verdict_minor = .("No serious violation"),
        verdict_doubtful = .("Doubtful"),
        verdict_serious = .("Serious violation"),
        crit_note = .("Crit (Molenaar & Sijtsma, 2000): below 40 no serious violation, 40-80 doubtful, above 80 serious. #ac: active comparisons; #vi: violations larger than the minimum; #zsig (or #tsig): significant violations."),
        levels_note = .("Within: the item scores of raters within each cluster; Between: the cluster means (two-level fit statistics of Koopman et al.)."),
        clusters_note = .("Each row is a cluster of items with a tied position in the fixed order; the statistics check whether the clusters keep their order for every rest-score group."),
        order_note = .("Fixed item order (codes in the order of the item list): %s."),
        order_bad = .("The order codes must be %d whole numbers, one per item, separated by commas or spaces."),
        ht_note = .("HT is computed on the items left after the backward selection (Ligtvoet et al., 2010). Below .30 inaccurate, .30-.40 weak, .40-.50 medium, .50 or higher high."),
        ht_low = .("Inaccurate ordering (HT < .30)"),
        ht_weak = .("Weak ordering (.30 ≤ HT < .40)"),
        ht_medium = .("Medium ordering (.40 ≤ HT < .50)"),
        ht_high = .("High ordering accuracy (HT ≥ .50)"),
        htb_meaning = .("Accuracy of the ordering between clusters"),
        htratio_meaning = .("Share of the ordering accuracy carried by the clusters"),
        ca_note = .("Each step removes the item with the worst local-dependence flags and checks the rest again (Straat et al., 2016). Kept: items in the final set, where the procedure flags no further local dependence; a stepwise procedure does not guarantee the largest such set."),
        w_note = .("W indices of the first step (all items). W1 and W3: positive local dependence with another item (largest value and number of flagged pairs); W2: negative local dependence. Flags use outlier rules on each index (Straat et al., 2016)."),
        w_failed = .("The W indices could not be computed because conditional association could not be computed: %s."),
        w_missing = .("The conditional association check did not return W indices with these settings, so this table has no values. The conditional association steps above are not affected."),
        doubtful = .("%s: items with doubtful violations (crit 40-80) (%d): %s. Inspect their curves before deciding; with large samples small, irrelevant violations become significant."),
        mono_ok = .("Monotonicity: no serious violation was detected with these settings. This supports, but does not by itself establish, ordering respondents by the total score: the monotone homogeneity model also requires one attribute and local independence, and with polytomous items the total score orders respondents only in a weaker, average sense (Hemker et al., 1997; see references)."),
        key_mono_ok = .("Monotonicity: no serious violations."),
        mono_serious = .("Monotonicity: items with serious violations (crit > 80) (%d): %s. For these items a higher rest score does not consistently mean a higher item score. Inspect their response functions: a sustained fall suggests an ambiguous or multidimensional item, which should be revised or removed."),
        key_mono_serious = .("Monotonicity: %d item(s) with serious violations (%s)."),
        key_mono_doubtful = .("Monotonicity: %d item(s) with doubtful violations."),
        mono_failed = .("Monotonicity could not be checked: %s."),
        iio_ok = .("Invariant item ordering: no item shows a serious violation, so the items keep the same order of difficulty across the attribute range."),
        key_iio_ok = .("Invariant item ordering: no serious violations."),
        iio_serious = .("Invariant item ordering: items with serious violations (crit > 80) (%d): %s. Their position in the difficulty order changes with the attribute level."),
        key_iio_serious = .("Invariant item ordering: %d item(s) with serious violations (%s)."),
        key_iio_doubtful = .("Invariant item ordering: %d item(s) with doubtful violations."),
        iio_removed = .("The backward selection removed %d item(s), in this order: %s. With them removed, the procedure detects no further violations under these settings; that is not proof that the remaining items have an invariant ordering."),
        key_iio_removed = .("Invariant item ordering: %d item(s) removed by the backward selection."),
        iio_ht = .("HT = %s: %s. HT tells how far apart the item response functions are, and so how reliably the items are ordered."),
        key_ht = .("Accuracy of the item ordering: HT = %s (%s)."),
        iio_failed = .("Invariant item ordering could not be checked: %s."),
        rest_ok = .("Rest-score method: no item shows a serious violation of nonintersection."),
        key_rest_ok = .("Rest-score method: no serious violations."),
        rest_serious = .("Rest-score method: items with serious violations of nonintersection (crit > 80) (%d): %s. Their item step response functions cross those of other items."),
        key_rest_serious = .("Rest-score method: %d item(s) with serious violations (%s)."),
        key_rest_doubtful = .("Rest-score method: %d item(s) with doubtful violations."),
        rest_failed = .("The rest-score method could not be computed: %s."),
        pmat_ok = .("P-matrix method: no item shows a serious violation of nonintersection."),
        key_pmat_ok = .("P-matrix method: no serious violations."),
        pmat_serious = .("P-matrix method: items with serious violations (crit > 80) (%d): %s."),
        key_pmat_serious = .("P-matrix method: %d item(s) with serious violations (%s)."),
        key_pmat_doubtful = .("P-matrix method: %d item(s) with doubtful violations."),
        pmat_failed = .("The P-matrix method could not be computed: %s."),
        ca_ok = .("Conditional association: no item was flagged for local dependence with these settings, which is consistent with local independence (not a proof of it)."),
        key_ca_ok = .("Local independence: no item flagged."),
        ca_removed = .("Conditional association: %d item(s) were removed for local dependence: %s. Check whether they share content, wording or a stimulus with other items; locally dependent items inflate scalability and reliability."),
        key_ca_removed = .("Local independence: %d item(s) removed (%s)."),
        ca_failed = .("Conditional association could not be computed: %s."),
        section_mono = .("Monotonicity"),
        section_iio = .("Invariant item ordering"),
        section_rest = .("Rest-score method"),
        section_pmat = .("P-matrix method"),
        section_ca = .("Conditional association"),
        key_not_run = .("Not checked in this run: %s. Their absence from the warnings says nothing about them."),
        interp_nothing = .("No check was selected."),
        interp_next = .("Next step: revise or remove items with serious violations, re-run Mokken Scale Analysis and these checks on the remaining items, and report crit, the removed items and HT (if invariant item ordering matters for your use).")
    ),

    aisp = list(
        intro = c(
            .("Automated item selection partitions a set of items into Mokken scales: groups of items in which every item has scalability Hi of at least a lower bound c, plus a set of unscalable items (Mokken, 1971; Sijtsma & Molenaar, 2002; see references)."),
            .("Use it when you do not yet know whether the items form one scale, several scales or none, for example when developing a questionnaire or re-examining an existing one.")
        ),
        bad_sequence = .("The sequence of lower bounds is empty: From must be smaller than To. Correct the values in Selection criterion."),
        boot_failed = .("The bootstrap could not be computed: %s."),
        boot_note = .("%d bootstrap samples, seed %d (the same seed and data reproduce the same values). The whole partition was reproduced exactly in a proportion of %s of the samples."),
        boot_failed_some = .("%d of %d bootstrap samples could not be analyzed (for example, an item without variation in the resample) and were left out."),
        key_boot_weak = .("Bootstrap stability: %d item(s) keep their scale-mates in fewer than half of the samples (%s); treat their assignment as uncertain."),
        key_boot_ok = .("Bootstrap stability: every scaled item keeps its scale-mates in at least half of the samples; the whole partition reappears in a proportion of %s."),
        failed = .("MokkenLab could not run the item selection: %s. Check that the items are item scores with variation, and with the genetic algorithm try a larger population or more generations."),
        z_changed = .("The original Z test was replaced by the Wald-based test, because it cannot test Hi against c or account for nested data."),
        start_ga = .("The genetic algorithm does not use a start set; the start set was ignored. Use Mokken's procedure to start the first scale from chosen items."),
        coef_failed = .("The scalability of this scale could not be computed: %s."),
        scales_note = .("Lower and Upper: 95% Wald-based confidence interval of H. Run Mokken Scale Analysis on each scale's items for intervals, tests and item-level detail."),
        membership_note = .("Scale numbers are labels in order of formation, not of quality. Hi is the scalability of the item within its own scale."),
        sequence_note = .("Each cell is the scale an item joins at that lower bound; 0 means unscalable."),
        interp_none = .("No scale could be formed with c = %s: no pair of items has a significant Hij of at least that value. The items do not share enough common ordering to form a Mokken scale. Lower c to explore weaker structures, review whether negatively worded items need reversing, or reconsider whether the items measure a common attribute."),
        key_none = .("Scale membership: no Mokken scale could be formed."),
        interp_one_all = .("Every item joined one single scale with c = %s. This supports treating the items as one scale; check its strength in the table above and its assumptions in Model Assumptions."),
        key_one_all = .("Scale membership: all items form one scale."),
        interp_many = .("The selection formed %d scales with c = %s. The items order respondents consistently within each group but not across groups, which suggests related but distinct attributes, or method effects such as item wording."),
        key_many = .("Scale membership: %d scales formed."),
        interp_scale = .("%s: %d items, H = %s (%s)."),
        interp_unscalable = .("Unscalable items (%d): %s. They did not reach Hi of c with any scale. Review their content: they may measure a different attribute, be poorly worded, or need reversing."),
        key_unscalable = .("Scale membership: %d unscalable item(s) (%s)."),
        interp_caution = .("The selection is exploratory and capitalizes on chance: with another sample the borderline items may move. Confirm the partition in new data, with the genetic algorithm, or with a sequence of lower bounds."),
        interp_next = .("Next step: run Mokken Scale Analysis on the items of each scale to obtain intervals and tests, then Model Assumptions to check monotonicity and, if needed, invariant item ordering."),
        interp_seq_intro = .("The selection was run for %d lower bounds from %s to %s."),
        interp_seq_split = .("From c = %s on, the items split into more than one scale (up to %d). This is the pattern of several related attributes: interpret the groupings that remain stable over neighbouring c values."),
        key_seq_split = .("Partition across lower bounds: the items split into several scales from c = %s (up to %d)."),
        interp_seq_one = .("At no lower bound did a second scale appear: as c rises items only become unscalable. This is the pattern of one attribute measured by items of different quality."),
        key_seq_one = .("Partition across lower bounds: never more than one scale (one-attribute pattern)."),
        interp_seq_30 = .("At c = .30, Mokken's usual criterion, the selection gives %d scale(s) and %d unscalable item(s)."),
        interp_seq_next = .("Next step: choose the lower bound at which the partition is stable and interpretable, run the selection with that single value, and evaluate each scale with Mokken Scale Analysis and Model Assumptions.")
    ),

    msa = list(
        intro = c(
            .("Mokken scale analysis evaluates whether a set of items forms a scale that orders respondents on one attribute, using nonparametric item response theory: it assumes only that the probability of a higher item score increases with the attribute, not a particular response function (Mokken, 1971; Sijtsma & Molenaar, 2002; see references)."),
            .("The scalability coefficient H compares the observed Guttman errors (a respondent passing a harder item step but failing an easier one) with the number expected if items were unrelated. Hij describes an item pair, Hi an item and H the whole scale. Mokken's rule of thumb: a scale needs H and every Hi of at least .30; .30 to .40 is weak, .40 to .50 moderate, .50 or higher strong."),
            .("Read the results in this order: the scale H with its interval and test, the item Hi values, item pairs with negative Hij, and then reliability, outliers and norms.")
        ),
        key_z_failed = .("Z tests (Scalability of the scale): the tests could not be computed: %s."),
        ci_note = .("Confidence intervals: %s%%, %s."),
        hij_note = .("A negative Hij means the two items order respondents in opposite directions: usually an unreversed negatively worded item or an item that measures a different attribute."),
        sets_note = .("Each row is one data set completed by two-way imputation with a different random error. Every other table of this analysis comes from the first set only; this table is a sensitivity check, not pooled multiple-imputation inference: no combination rule is applied, because their validity for Mokken statistics has not been established."),
        group_small = .("groups with fewer than two cases: %s"),
        group_failed = .("The coefficients could not be computed by group: %s. Each group needs enough cases with variation on every item."),
        key_groups = .("Scalability by group: H ranges from %2$s to %3$s across %1$d groups."),
        rel_none = .("No reliability coefficient was selected."),
        rel_failed = .("Reliability could not be computed: %s."),
        rel_value_na = .("This coefficient could not be estimated for these data."),
        lcrc_note = .("Estimated with %d latent classes (%s). LCRC depends on the number of classes and on the starting values of the latent class model. MokkenLab fixes the seed of those starting values, so the same data give the same LCRC on every run (see the reproducibility record); re-run it with another number of classes and report the range if the values differ."),
        lcrc_auto = .("number of items minus one, mokken's default"),
        lcrc_manual = .("fixed by you"),
        errors_none = .("Select G+ or O+ to compute outlier statistics."),
        errors_failed = .("The outlier statistics could not be computed: %s."),
        errors_note = .("G+ counts each respondent's Guttman errors, weighted by item-step popularity; O+ counts infrequent item-score patterns (Zijlstra et al., 2007; see references). U1 is Tukey's upper fence (Q3 + 1.5 IQR) and U2 the medcouple-adjusted fence for skewed distributions (Hubert & Vandervieren, 2008; see references). Respondents above U2 are the clearest outlier candidates."),
        bounds_polytomous = .("Correlation bounds (Ellis, 2014) are defined only for dichotomous items; these items have more than two score categories."),
        bounds_none = .("Select lower bounds, upper bounds or both."),
        bounds_failed = .("The correlation bounds could not be computed: %s."),
        bounds_note = .("In a unidimensional monotone model, each inter-item correlation must lie between bounds derived from the other items (Ellis, 2014; see references). L1 and U1 overestimate the lower and upper bound, L2 and U2 underestimate them, so a correlation below L2 or above U1 is a clear violation and one below L1 or above U2 only a possible one."),
        bounds_invalid_upper = .("For %d item pair(s), mokken returned an upper bound outside the range of a correlation (-1 to 1). Such a bound cannot be crossed or respected in any meaningful way, so it is shown but not used in the verdict, which then rests on the lower bounds."),
        key_bounds = .("Correlation bounds: %d item pair(s) violate the bounds expected under one monotone latent variable."),
        norms_failed = .("The norm statistics could not be computed: %s."),
        norms_note = .("Total score = sum of the %d item scores (negatively worded items reversed). These are norm statistics of this sample, not norms for a population; they become norms only if the sample represents the population you compare people with. Standard errors follow Oosterhuis et al. (2017; see references)."),
        z_note_original = .("z: original Z test of each coefficient against zero (Mokken, 1971); p is one-sided."),
        z_note_bound = .("z: %2$s test of each coefficient against the lower bound %1$s; p is one-sided (coefficient larger than the bound)."),
        interp_h_na = .("The scale H could not be estimated, so the scale cannot be evaluated. Check the item scores and the messages in Notes."),
        interp_h_low = .("The scale H is %s, below Mokken's minimum of .30. The items do not order respondents consistently enough to be summed into one scale score: there are almost as many Guttman errors as would be expected if the items were unrelated. This usually happens when the items measure more than one attribute or include items unrelated to the rest. Run Automated Item Selection to see whether the items split into separate scales."),
        interp_h_ok = .("The scale H is %s: a %s. Taken together, the items order respondents more consistently than unrelated items would. This is necessary but not sufficient for using their sum score: a single H does not show that the items measure one attribute (a set made of two strong subscales can still reach it; check Automated Item Selection) nor that the model assumptions hold (check Model Assumptions)."),
        interp_ci_low = .("The lower limit of the confidence interval of H (%s) is below .30, so this sample does not rule out that the scale is unscalable. Interpret its strength with caution, and prefer a test against .30 (Wald-based or range-preserving) to the point estimate."),
        key_h = .("Scalability of the scale: H = %s, %s."),
        key_ci_low = .("Scalability of the scale: the confidence interval of H reaches below .30."),
        interp_low_items = .("Items with Hi below .30 (%d): %s. In this item set, each of them orders respondents less consistently with the rest than Mokken's criterion requires. Before removing any, check whether it needs reversing and whether the set mixes subscales: an item can fit its own subscale well and still have a low Hi in a mixed set. If you remove items, do it one at a time and re-run the analysis, because every Hi changes when an item is removed."),
        key_low_items = .("Item scalability: %d item(s) with Hi below .30 (%s)."),
        interp_items_ok = .("Every item has Hi of at least .30, so each item contributes to ordering respondents."),
        interp_z_nonsig = .("Items whose Hi is not significantly larger than %s (%d): %s. Their point estimates may meet the criterion, but the sample does not provide enough evidence; a larger sample or the removal of weaker items would clarify it."),
        key_z_nonsig = .("Item scalability: %d item(s) not significantly above %s."),
        interp_neg_pairs = .("Item pairs with a negative estimated Hij (%d): %s. In the population the monotone homogeneity model requires every Hij to be non-negative. A clearly negative estimate usually signals an item that has not been reversed or that measures a different attribute; an estimate close to zero may be sampling error, so judge its size and standard error before drawing conclusions."),
        key_neg_pairs = .("Item-pair scalability: %d pair(s) with negative Hij."),
        interp_sets = .("Across the completed data sets, H ranges from %s to %s. A narrow range means the conclusions do not depend on the imputed scores."),
        interp_rel = .("The Molenaar-Sijtsma reliability of the total score is %s. MS uses the item-step response functions estimated under the double monotonicity model, so it is most trustworthy when invariant item ordering holds (check it in Model Assumptions). High reliability does not show that the total score measures a single attribute: a sum of two correlated subscales can be very reliable."),
        key_rel = .("Reliability: MS = %s."),
        interp_errors = .("%d of %d respondents have more Guttman errors than the skew-adjusted fence U2. Their response patterns are unusually inconsistent with the item ordering: possible careless responding, misunderstanding or a different response process. Inspect them before deciding; do not remove them automatically."),
        key_errors = .("Guttman errors: %d respondent(s) above the skew-adjusted fence."),
        interp_errors_none = .("No respondent has more Guttman errors than the skew-adjusted fence U2, so no response pattern is extreme once the skewness of the error counts is taken into account. %d respondent(s) pass only Tukey's fence U1, which assumes a symmetric distribution and over-flags skewed counts; inspect them only if you have a substantive reason."),
        norms_perc_range = .("At the extremes of the score range, the Wald-based interval of a percentile rank can pass 0 or 100 (Oosterhuis et al., 2017). The values are shown as mokken computes them; read such limits as 0 or 100. The plot draws the band within the possible range."),
        interp_next_ok = .("Next step: check the model assumptions (monotonicity, and invariant item ordering if you need items ordered the same way for every respondent) in Model Assumptions before using the sum score."),
        interp_next_aisp = .("Next step: run Automated Item Selection with the same items to find the subsets that do form Mokken scales, then check the model assumptions for each scale."),
        interp_imputed = .("Missing scores were completed by two-way imputation; report the number of imputed scores and the seed with the results."),
        fit_none = .("Select at least one person-fit statistic."),
        fit_failed = .("The person-fit statistics could not be computed: %s."),
        fit_note = .("Gnormed is the number of Guttman errors over its maximum for the respondent's total score, and U3 compares the respondent's pattern with the Guttman pattern of the same total score using the log-odds of the item steps; both run from 0 (Guttman pattern) to 1 (reversed pattern), so high values signal misfit (Emons, 2008; see references). Ht is the respondent's scalability with the other respondents across the items (Sijtsma, 1986; see references); low values signal misfit. Respondents with the lowest or highest possible total score are left out, because every such pattern is a Guttman pattern."),
        fit_fence_note = .("The fences are descriptive, not tests: Tukey's fence (quartile plus or minus 1.5 IQR) and the fence of the adjusted boxplot for skewed distributions (Hubert & Vandervieren, 2008; see references), above for Gnormed and U3, below for Ht. They flag the patterns that stand apart in this sample; a flagged pattern deserves inspection, not automatic removal."),
        fit_ht_polytomous = .("Ht is defined for dichotomous items only; these items have more than two score categories."),
        fit_ht_empty = .("Ht could not be computed for any respondent: every respondent has the lowest or highest possible total score, where Ht is not defined."),
        interp_fit = .("Person fit: %d of %d respondents pass the skew-adjusted fence of at least one person-fit statistic (Gnormed, U3 or Ht). Their response patterns are unusually inconsistent with the order of the item steps: careless or random responding, misunderstanding of items, or a response process different from the rest of the sample. Inspect these patterns, and compare the results with and without them before removing anyone (Meijer & Sijtsma, 2001; see references)."),
        interp_fit_none = .("Person fit: no respondent passes the skew-adjusted fence of the person-fit statistics, so no response pattern stands apart from the rest of the sample."),
        key_fit = .("Person fit: %d respondent(s) with patterns beyond the skew-adjusted fence."),
        key_fit_short = .("Person fit with only %d items: the statistics have little power, so few flags do not prove consistent responding."),
        fence_beyond_high = .("This fence lies above the largest observed value (%s), so it cannot flag anyone. The skew adjustment widens the fence when the distribution has a long right tail; read Tukey's fence as a looser screen, keeping in mind that both fences are descriptive."),
        fence_beyond_low = .("This fence lies below the smallest observed value (%s), so it cannot flag anyone. The skew adjustment widens the fence when the distribution has a long left tail; read Tukey's fence as a looser screen, keeping in mind that both fences are descriptive."),
        interp_fit_stats = .("Respondents beyond the skew-adjusted fence, by statistic: %s."),
        interp_fit_agree = .("%d of them are flagged by every statistic computed. A pattern flagged by all the statistics is the most consistent evidence of misfit; a pattern flagged by only one deserves a closer look before any conclusion, because each statistic weighs errors differently."),
        interp_fit_rows = .("Rows of the flagged respondents in the data: %s."),
        interp_fit_rows_more = .("Rows of the flagged respondents in the data: %s, and %d more. Save the statistics as new variables (Save box) to filter them in the spreadsheet."),
        interp_fit_next = .("To judge their impact, save the statistics, filter out the flagged respondents and repeat the analysis: if H, Hi and the reliability barely change, the misfitting patterns do not drive the conclusions; if they change markedly, report both results. Read each flagged pattern before deciding: an aberrant pattern can come from careless or random responding, from misunderstanding the items, or from a respondent for whom the attribute is expressed differently."),
        interp_fit_excluded = .("%d respondent(s) with the lowest or highest possible total score have no person-fit value: their patterns are perfect Guttman patterns by construction, so they carry no information on fit."),
        interp_fit_short = .("With only %d items the person-fit statistics have little power: many aberrant patterns cannot be told apart from ordinary ones, so a small number of flagged respondents does not show that everyone answered consistently (Emons, 2008; see references)."),
        ov_total = .("Total score: sum of the item scores, negatively worded items reversed (MokkenLab)."),
        ov_z = .("Standard score of the total score in this sample (mokken check.norms)."),
        ov_perc = .("Percentile rank of the total score in this sample (mokken check.norms)."),
        ov_sta9 = .("Stanine of the total score, from the stanine boundaries of this sample (mokken check.norms)."),
        ov_gnormed = .("Normed Guttman errors: 0 = Guttman pattern, 1 = reversed pattern (MokkenLab)."),
        ov_u3 = .("U3 person-fit statistic for item steps: high values signal misfit (MokkenLab)."),
        ov_ht = .("Ht person scalability: low values signal misfit (MokkenLab).")
    ),

    # Theoretical Subscales.
    # ES: Subescalas teóricas.
    subscales = list(
        intro = .("Theoretical Subscales evaluates a structure you define: assign the items of each subscale, as stated by the theory or the test manual, to its own box. The analysis reports the scalability of each subscale, how every item scales with its own subscale and with the others, how strongly the subscales hang together, monotonicity and invariant item ordering within each subscale, confirmatory DETECT, and how the automated item selection would group the same items. It is not a confirmatory factor analysis: it gives no fit indices and allows no cross-loadings."),
        too_few_subscales = .("Define at least two subscales, each with at least two items. To evaluate a single set of items, use Mokken Scale Analysis."),
        small_subscale = .("The following subscales have fewer than two items: %s. A scalability coefficient needs at least one pair of items, so add items to them or remove them."),
        duplicated = .("The following items are assigned to more than one subscale: %s. In a partition each item belongs to exactly one subscale; keep each item in one box."),
        duplicated_names = .("Two or more subscales have the same name (%s). Give each subscale its own name so the tables can tell them apart."),
        scale_failed = .("The coefficients of this subscale could not be computed: %s."),
        mono_failed = .("Monotonicity could not be checked in this subscale: %s."),
        iio_failed = .("Invariant item ordering could not be checked in this subscale: %s."),
        iio_small = .("Invariant item ordering needs at least three items in a subscale."),
        rel_failed = .("The reliability of this subscale could not be computed: %s."),
        scales_note = .("H, its standard error and interval are computed within each subscale, as in Mokken Scale Analysis of its items alone. Lowest Hi is the weakest item of the subscale. MS is the Molenaar-Sijtsma reliability of its total score."),
        mono_note = .("Monotonicity: violations of a nondecreasing item response function in the subscale (mokken defaults), and how many are significant."),
        iio_note = .("Invariant item ordering: method MIIO with backward item selection (mokken defaults); HT is computed for the items kept."),
        cross_super = .("Hi with each subscale"),
        cross_note = .("Each cell is the scalability of the item with the items of that subscale (itself excluded): the covariances of the item with those items over their maximum given the marginal distributions, the same ratio that defines Hi (Mokken, 1971; see references). With its own subscale it equals the item's Hi in that subscale."),
        fit_ok = .("Fits its subscale"),
        fit_low = .("Below c in its subscale"),
        fit_other = .("Scales better with %s"),
        fit_low_other = .("Below c; scales better with %s"),
        fit_negative = .("Negative Hi in its subscale; check whether it is reversed"),
        interp_subscale = .("%s (%d items): H = %s, %s; its weakest item is %s (Hi = %s)."),
        interp_subscale_ms = .("Molenaar-Sijtsma reliability of its total score: %s."),
        interp_item_move = .("%s: Hi = %s with its own subscale (%s) and %s with %s."),
        interp_detect_bands = .("DETECT below 20 is read as essentially unidimensional, 20 to 40 as weak, 40 to 100 as moderate and above 100 as strong multidimensionality (Roussos & Ozbek, 2006; see references); ASSI of at least .25 with RATIO of at least .36 suggests approximate simple structure (Jang & Roussos, 2007; see references)."),
        interp_detect_low = .("A DETECT this low means the conditional covariances between subscales are small compared with those within them. It can arise because one attribute dominates, but also because the subscales are correlated or the partition holds items that do not fit; it is not proof that a total score is better. Weigh it against the scalability between subscales: if the item pairs between subscales stay clearly below the subscales' own H, the subscales remain distinct."),
        interp_detect_negative = .("Items with negative Hi in their own subscale lower DETECT and blur the structure: declare reversed items and re-run before interpreting DETECT."),
        between_note = .("Off the diagonal: the scalability of the item pairs formed by one item of each subscale. On the diagonal: H of each subscale. Values near those of the diagonal mean the subscales are hardly distinguishable as Mokken scales; values close to 0 mean they share little. Scalability alone does not establish separate dimensions (Smits et al., 2012; see references)."),
        detect_theory = .("Theoretical subscales"),
        detect_aisp = .("Automated item selection (c = %s)"),
        detect_failed = .("DETECT could not be computed: %s."),
        detect_note = .("DETECT (Zhang & Stout, 1999; see references) is 100 times the mean conditional covariance of the item pairs, counted positively within a set and negatively between sets; each conditional covariance averages the estimates given the rest score and given the total score. Reading of the value (Roussos & Ozbek, 2006; Jang & Roussos, 2007; see references): below 20 essentially unidimensional, 20 to 40 weak, 40 to 100 moderate and above 100 strong multidimensionality, captured by this partition. ASSI of at least .25 and RATIO of at least .36 indicate approximate simple structure. Unscalable items of the automated selection count as sets of one item."),
        detect_uni = .("Essentially unidimensional"),
        detect_weak = .("Weak multidimensionality"),
        detect_moderate = .("Moderate multidimensionality"),
        detect_strong = .("Strong multidimensionality"),
        detect_simple = .("%s; approximate simple structure"),
        detect_negative = .("The partition does not match the conditional covariances"),
        aisp_failed = .("The automated item selection could not be run: %s."),
        aisp_unscalable = .("Unscalable"),
        aisp_note = .("Automated item selection of all the items (Mokken's procedure, lower bound c = %s). Adjusted Rand index between both partitions: %s (1 = identical partitions, about 0 = agreement expected by chance; Hubert & Arabie, 1985; see references)."),
        scores_note = .("Total score of each subscale (sum of its item scores, negatively worded items reversed)."),
        interp_scales_ok = .("Every subscale reaches H of at least %s (from %s to %s): taken separately, the items of each subscale order respondents consistently."),
        interp_scales_low = .("Subscales with H below %s (%d): %s. Their items do not order respondents consistently enough to be summed into one subscale score. Check whether some items need reversing, belong to another subscale (see the table of item scalability with each subscale) or measure something else."),
        interp_items_low = .("Items with Hi below %s in their own subscale (%d): %s. In their subscale they order respondents less consistently than the criterion requires."),
        interp_items_negative = .("Items with negative Hi in their own subscale (%d): %s. A negative Hi means the item orders respondents against the rest of its subscale; the most common cause is a negatively worded item not declared under Negatively worded items."),
        interp_items_other = .("Items that scale better with another subscale than with their own (%d): %s. They may be assigned to the wrong subscale, or tap content shared by two subscales; revise their content before moving them, and confirm any change in new data."),
        interp_items_ok = .("Every item scales with its own subscale at least as well as with any other, and none is below %s in its subscale, so the assignment of the items is consistent with the data."),
        interp_between = .("Between subscales, the scalability of the item pairs ranges from %s to %s, while the subscales themselves reach %s to %s. The smaller the gap, the more the subscales behave as a single scale; a large gap supports keeping them apart."),
        interp_detect = .("Confirmatory DETECT of the theoretical subscales is %s (%s), with ASSI = %s and RATIO = %s."),
        interp_detect_aisp = .("For comparison, the partition of the automated item selection reaches DETECT = %s. A partition with clearly larger DETECT captures the multidimensionality of the items better."),
        interp_aisp = .("The automated item selection groups the items with an adjusted Rand index of %s with respect to your subscales. Agreement close to 1 means the data, explored without your structure, arrive at it; low agreement means the empirical grouping differs and deserves a look at the items that change place."),
        interp_mono = .("Monotonicity: %d significant violation(s) in %s. The total score of those subscales may not order respondents on the attribute; inspect them in Model Assumptions with the items of each subscale."),
        interp_mono_ok = .("Monotonicity: no significant violations within any subscale."),
        interp_next = .("Next step: run Mokken Scale Analysis and Model Assumptions on the items of each subscale you keep, and report the subscales with their own H and reliability. A good result here does not make a confirmatory factor analysis unnecessary when the use of the scores requires one."),
        key_scales = .("Scalability of each subscale: H from %s to %s."),
        key_scales_low = .("Scalability of each subscale: %d subscale(s) below c (%s)."),
        key_items_other = .("Item scalability with each subscale: %d item(s) scale better with another subscale."),
        key_items_negative = .("Negative Hi in the own subscale (%s): check whether these items are negatively worded and should be declared as such."),
        key_items_low = .("Item scalability with each subscale: %d item(s) below c in their own subscale."),
        key_detect = .("Confirmatory DETECT: %s (%s)."),
        key_aisp = .("Agreement with the automated item selection: adjusted Rand index %s."),
        key_mono = .("Monotonicity: %d significant violation(s) within the subscales."),
        repro_own = .("# Item scalability with each subscale, scalability between subscales and DETECT are computed by MokkenLab (R/nirt-helpers.R), not by mokken.")
    )
)

# -----------------------------------------------------------------------------
# Lookup helpers.
# ES: Funciones de búsqueda.
#
# .mk_text() resolves (section, key) in the table of the current run, built
# on first use, and shows a visible "[missing text: ...]" marker for an
# unknown key, so a missing string is caught in review instead of rendering
# as an empty paragraph.
#
# ES: .mk_text() resuelve (sección, clave) en la tabla de la ejecución
# actual, armada en el primer uso, y muestra una marca visible
# "[missing text: ...]" para una clave desconocida, para que un texto
# faltante se detecte en revisión en lugar de mostrarse vacío.
# -----------------------------------------------------------------------------
.mk_text <- function(lang, section, key) {
    if (is.null(lang$texts))
        lang$texts <- .mk_text_table(lang$tr)
    value <- lang$texts[[section]][[key]]
    if (is.null(value))
        value <- paste0("[missing text: ", section, ".", key, "]")
    value
}

.mk_clean_text <- function(x) {
    x <- unlist(x, recursive = TRUE, use.names = FALSE)
    x <- as.character(x)
    x <- gsub("[\t\r\n]+", " ", x)
    x <- gsub(" +", " ", x)
    x <- trimws(x)
    x[nzchar(x)]
}
