# MokkenLab 1.1.2 (released 2027-01-01, DOI 10.5281/zenodo.25867266)

Fixes from the jamovi audit of 1.1.1 (2026-12-31). No option is renamed, so
analyses saved with 1.1.1 open unchanged.

* **Saved columns and plots follow the grouping and cluster variables
  (fix).** Respondents with no value on the grouping or cluster variable of
  Mokken Scale Analysis are left out of the whole analysis, so choosing,
  changing or removing either variable can change the sample. The nine saved
  columns (total score, z, stanine, percentile rank, G+, O+, Gnormed, U3, Ht)
  and the Guttman errors, person-fit, item scalability, Hij and norms plots
  did not clear with these variables, so jamovi could keep values and
  pictures from the earlier sample while the tables showed the new one. Every
  result that depends on the data now clears with both variables. A test
  reads the results definitions and checks this for every variable that can
  drop respondents (grouping, cluster and subject variables in all
  analyses).
* **Ht notice.** On polytomous items, ticking only "Person fit" no longer
  opens the report with a warning about Ht, which is on by default. The
  reason stays as a footnote on the Ht row of the Person fit table. The
  notice at the top now appears only when the Ht column was asked to be
  saved and Ht has no values.
* **`data/README.md`.** The expected person-fit results name the fences as
  the table does (Tukey fence, Adjusted fence) and give the count for both:
  on A1-A4 and B4 of `mokkenlab_sim_subscales.csv`, Gnormed flags 25
  respondents (10 of the 20 random responders) beyond the Tukey fence and 9
  (4 of them) beyond the Adjusted fence, the one the interpretation counts.

# MokkenLab 1.1.1 (released 2026-12-31, DOI 10.5281/zenodo.25829871)

Fixes from the jamovi audit of 1.1.0 (2026-12-25). No option is renamed, so
analyses saved with 1.1.0 open unchanged.

* **Person fit: skew-adjusted fence with tied values (fix).** The medcouple
  behind the adjusted fence gave pairs tied at the median an off-centre
  pattern of -1, 0 and +1, so with tied values, common on short scales, the
  skewness and the fence were biased (a symmetric sample such as 1, 2, 2, 2, 3
  gave -1 instead of 0). It now uses the balanced pattern of Brys et al.
  (2004) and matches `robustbase::mc()`. This changes the adjusted fence and
  the flagged respondents of Gnormed, U3 and Ht in the Person fit table, plot,
  key findings and interpretation; for example, on `mokkenlab_transreas.csv`
  with T01L, T04W, T08W, T10W, T11P and T12P the Gnormed fence moves from
  0.418 to 0.537 and the flagged respondents from 47 to 26. The saved Gnormed,
  U3 and Ht columns and the G+/O+ fences (from mokken) are not affected.
* **Ht.** One definition of dichotomous items for the table and the
  statistic: every item with at most two observed values, whatever its coding
  (0/1, 1/2 or 0/2). When Ht is asked for, by its checkbox or by its saved
  column, and has no values, a notice at the top says why, and Ht is left out
  of the counts ("flagged by every statistic").
* **Person fit and Guttman errors tables** lay out their rows from the
  checkboxes before the results arrive, so they no longer change shape.
* **Save box.** The nine saved columns of Mokken Scale Analysis (total score,
  z, stanine, percentile rank, G+, O+, Gnormed, U3, Ht) are now together in
  one Save box.
* **Highlight significant results** now sits under the plot it colours (item
  scalability plot in Mokken Scale Analysis, violation profile in Model
  Assumptions) and is enabled only when it has an effect (with Z tests on, in
  Mokken Scale Analysis).
* **Theoretical Subscales.** A subscale without a name takes the first free
  "Subscale k", so deleting a subscale and adding another never repeats a
  name. Confirmatory DETECT computes the conditional covariances once, keeps
  them in the cache, and scores both the theoretical and the AISP partitions
  from them. The reproducibility record shows the two-way imputation seed, as
  in the other analyses.
* **References.** Sijtsma (1986) has a link, and the Person fit table cites
  PerFit (Tendeiro et al., 2016).
* `data-raw/simulate_datasets.R` no longer writes files to `/tmp`.

## Report Content

* **Report Content › Help texts.** The option that showed the "How to read"
  blocks is now called **Help texts** (*Ayudas* in Spanish) and holds every
  fixed text of the report: the block before each table and, new, the "How to
  read this plot" paragraph under each plot. With it off (the default), each
  plot keeps only what it shows in these data, under the heading "What this
  plot shows". The option keeps its internal name (`showGuides`), so saved
  analyses open unchanged. In Spanish the box is now **Contenido del
  reporte**.

# MokkenLab 1.1.0 (released 2026-12-25, DOI 10.5281/zenodo.25642423)

New analysis and new options. Requires jamovi 28.14 or later (`minApp:
28.14.0`); jamovi 2.7 users keep MokkenLab 1.0.5. Existing options are not
renamed, so analyses saved with 1.0.5 open with the same results.

## New analysis

* **Theoretical Subscales** (Mokken Lab > Scaling). The user assigns items to
  named subscales (same list pattern as EGAnetLab's theoretical structure)
  and gets, per subscale, H with standard error and confidence interval, the
  minimum Hi, reliability (MS), a monotonicity summary and, optionally, the
  IIO check. Structure checks: Hi of every item with its own and with every
  other subscale (flags items that fit another subscale better), H between
  subscales, confirmatory DETECT with ASSI and RATIO (Zhang & Stout, 1999),
  and agreement with the AISP partition (adjusted Rand index). Subscale
  totals can be saved as new data columns, and a heat map shows the cross Hi
  matrix. An item is pointed to another subscale only when it reaches c
  there, and an item with negative Hi in its own subscale is flagged as
  possibly reversed (also listed under Points of uncertainty).

## Changes visible to users

* **Person fit in Mokken Scale Analysis.** Normed Guttman errors (Gnormed),
  U3 and Ht, computed inside the module, with adjusted boxplot cut-offs, a
  summary table, a distribution plot and optional output variables.
* **Scores and norms as output variables.** The total score, z score,
  stanine and percentile rank can be saved to the data set.
* **Colour for significant results.** The Hi plot of Mokken Scale Analysis
  and the criterion plot of the scale check can highlight significant results
  with a colour picked by the user (jamovi 28.14 ColorPicker).
* **Weights are declared.** AISP and the scale check accept jamovi
  frequency weights by replicating cases (`weightsSupport: auto`); Mokken
  Scale Analysis, Multilevel MSA and Theoretical Subscales declare that they
  do not use them (`weightsSupport: none`), because person-level outputs and
  multilevel structure cannot be replicated safely.

* **Deeper report texts for the new sections.** Theoretical Subscales gains
  "How to read each table" blocks (subscale table, item scalability with each
  subscale, scalability between subscales, confirmatory DETECT, comparison
  with AISP) and an interpretation with one sentence per subscale, the Hi
  values behind each suggested move and the reading bands of DETECT. Person
  fit gains its own "How to read" block and an interpretation that counts the
  flags by statistic, says how many respondents every statistic flags, lists
  their rows, explains why extreme total scores have no value, warns about
  low power on short scales and proposes a with/without comparison.
* **Every plot is explained.** Under each of the 16 plots of the module a
  "How to read this plot" block says how to read it and what this plot shows
  (for example the weakest item, the pairs with negative Hij, the respondents
  beyond the fence or the items with serious violations).
* **LCRC is the same on every run.** The latent class model behind LCRC
  starts from random values; MokkenLab now fixes its seed (restoring R's
  random state afterwards) and reports it in the reproducibility record.
* The interpretation of a low confirmatory DETECT no longer suggests that a
  total score is better: it asks to weigh DETECT against the scalability
  between subscales and to declare reversed items first.
* A fence that lies outside the observed range (for example the
  skew-adjusted fence of O+) now carries a footnote saying it cannot flag
  anyone.
* Numbers that round to zero are printed as 0.00 instead of -0.00 in the
  summaries and interpretations.
* **Two simulated example datasets** in the Data Library: subscales with a
  misassigned item and random responders, and dichotomous items with reversed
  Guttman patterns. `data/README.md` lists what each analysis should find.

## Internal changes

* New `R/nirt-helpers.R` (Hi by subscale, H between subscales, confirmatory
  DETECT, adjusted Rand index, person fit, medcouple and adjusted boxplot
  fences), checked against mokken and sirt in `tests/testthat`.
* The CI installs jmvcore from jamovi's repository (OptionColor) and sirt for
  the DETECT check.

# MokkenLab 1.0.5 (released 2026-11-29, DOI 10.5281/zenodo.24648390)

Cleanup from the jamovi module audit of 1.0.4 (2026-11-28). No option is
renamed, no result changes and nothing visible changes, so saved analyses
are not affected.

## Internal changes

* **One icon route.** The ribbon button is drawn only from `menuIcons:` in
  `jamovi/0000.yaml`, which maps the *Mokken Lab* menu group to
  `jamovi/icons/mokkenlab.svg`. The unused `icon:` key and the file it
  pointed to, `jamovi/assets/mokkenlab-icon.png`, were removed, so the PNG is
  no longer packaged into the module.
* The leftover `docs/logo/analysis-mokkenlab.svg`, an older copy of the
  ribbon artwork that nothing referenced, was removed.
* `ARCHITECTURE.md` and `DEVELOPER_GUIDE.md` now describe the real
  `jamovi/` and `inst/` folders (icons and translations) instead of an
  `assets/` folder.

# MokkenLab 1.0.4 (released 2026-11-22, DOI 10.5281/zenodo.24441938)

Wording fixes from the jamovi module audit of 1.0.3 (2026-11-21). No option
is renamed and no result changes, so saved analyses are not affected.

## Changes visible to users

* **The W indices note no longer names an R function.** When the
  conditional association check returns no W indices, the note under "W
  indices of local dependence" now says "The conditional association check
  did not return W indices…" instead of naming `check.ca()` (EN/ES).

## Internal changes

* The code comment above `.plotPmatrix` now gives the right direction
  (least to most popular), matching the plot and its label (EN/ES).
* The comments on `showGuides` in the four `.a.yaml` files now say the
  guides are off by default, which is what `default: false` does.

# MokkenLab 1.0.3 (released 2026-11-20, DOI 10.5281/zenodo.24406603)

Plot readability, found while writing the tutorial article.

## Changes visible to users

* **Short scales are plotted whole.** In Model Assumptions, when Items to
  plot is empty, the item response function and P-matrix plots now draw the
  first 12 items instead of the first six, so a scale of up to 12 items is
  shown complete. The pair plots (invariant item ordering and rest-score
  method) still draw the pairs among the first six items, which keeps them
  at 15 panels. The label now says so: "Items to Plot (Empty = First 12;
  Pairs: First 6)", and the explanation of each plot repeats the rule.
* **Color bar titles no longer cover a label.** In the Hij heat map
  (Scalability) and the bootstrap co-membership plot (Automated Item
  Selection), the legend title sits centered above a wider color bar, so
  "Hij" and "Same scale" no longer overlap -1.0 or 0.00.
* **Panel titles are not cut.** The panels of the item response function
  and P-matrix plots show the item on one line and the curve type or matrix
  on the next, so titles such as "ISRFs P(X ≥ k)" fit narrow panels.

* **The P-matrix plot reads in the right direction.** mokken orders the
  columns of P(++) and P(--) from the least to the most popular item step,
  so under the double monotonicity model the P(++) lines rise and the P(--)
  lines fall. The x-axis label and the explanation said the opposite (most
  to least popular; P(++) going down); both now match the plot (EN/ES).

## Internal changes

* New helper `.mk_colourbar()` in `R/shared-helpers.R`.
* Tests in `tests/testthat/test-plots.R` cover the default items, the
  two-line panel titles and the color bar guide.

# MokkenLab 1.0.2 (released 2026-11-18, DOI 10.5281/zenodo.24339275)

Version for the jamovi Library, with the change requested in jamovi's audit
of 1.0.1 (2026-11-17).

## Changes visible to users

* **The W indices table no longer disappears.** When W indices is ticked in
  Model Assumptions, the table stays in place even if it cannot be filled,
  and its note says why: conditional association could not be computed, or
  `check.ca()` returned no W indices with these settings.

## Internal changes

* `msacheck` no longer calls `setVisible(FALSE)` on `caW`; its visibility
  follows only `(checkCA && caWindex)`. A regression test in
  `tests/testthat/test-audit.R` covers both paths.

# MokkenLab 1.0.1 (released 2026-11-17, DOI 10.5281/zenodo.24305198)

Version resubmitted to the jamovi Library, with the changes requested in
jamovi's second audit of 1.0.0 (2026-11-13).

## Changes visible to users

* **A long bootstrap can be interrupted.** The bootstrap stability of the AISP
  partition calls jamovi's checkpoint once per resample, so changing an
  option or unticking the box stops the run instead of waiting for every
  remaining resample. A stopped run is never cached.
* **Model Assumptions tables keep their layout.** The Monotonicity,
  Invariant item ordering, Rest-score method, P-matrix method and W indices
  tables show one row per item (two, Within and Between, with a cluster
  variable) from the start, instead of growing when the results arrive.
* **Plot checkboxes are greyed out** until the option they need is set:
  the monotonicity, IIO, rest-score and P-matrix plots in Model Assumptions,
  and the percentile rank and group plots in Scale Analysis.

## Internal changes

* The restart signal of `private$.checkpoint()` passes through the error
  handlers of `.mk_capture()` and of each resample (`.mk_is_restart()`).
* `msacheck` has an `.init()` that lays out the item rows; W indices use
  `rows: (vars)`.
* "About your choices" headings are whole translatable sentences with the
  value as a placeholder, and the two clauses that were appended to another
  sentence are now full alternative sentences. `catalog.pot`, `es.po` and
  `inst/i18n/es.json` updated (719 entries, all translated).
* Regression tests for the four findings in `tests/testthat/test-audit.R`.
* Version 1.0.1 in `DESCRIPTION`, `0000.yaml` and every `.a.yaml`.
* The group plot of Scale Analysis keeps its visibility rule in the R code:
  jmvcore cannot evaluate `(groupVar && groupPlot)` in `.r.yaml` while
  `groupVar` is empty. Its checkbox is greyed out with `enable: (groupVar)`.

# MokkenLab 1.0.0 (released 2026-11-10, DOI 10.5281/zenodo.24119065)

Version submitted to the jamovi Library, after jamovi's own review.

## Changes visible to users

* **One language setting.** Results, guides and interpretations now follow
  jamovi's language (Settings › Language), like the interface. The
  per-analysis "Report language" option is removed. Switching jamovi's
  language takes effect on the next run, without restarting.
* **Plot colours follow jamovi.** The module's own palette option (Okabe-Ito,
  viridis) is removed; every plot uses the theme and palette chosen in
  jamovi's settings.
* **"How to read each table" is off by default**, and the options for guides,
  key findings and the reproducibility record are grouped in a collapsed
  **Report Content** box.
* **Warnings from mokken appear as jamovi notices** at the top of the
  results, instead of a notes block at the end.
* The equivalent R code of the reproducibility record is a separate
  preformatted block that can be copied as is.
* Option boxes use Title Case, as in other jamovi modules.

## Internal changes

* Version 1.0.0 in `DESCRIPTION`, `0000.yaml` and every `.a.yaml`; `rlang`
  declared in Imports.
* All report text is in jamovi's translation catalog: `.()` in the R sources,
  synchronized with `jamovi/i18n/es.po` (706 entries, all translated).
  `ARCHITECTURE.md` §12 is corrected: `.()` does not freeze at the language
  of the R process.
* The cache keeps only the parts of each mokken result that the report reads
  and is capped at 8 entries and 2 MB, so .omv files stay small. Item names
  are hashed as bytes, because mokken attaches attributes to them and changed
  the key from one run to the next.
* Table rows and columns that depend only on the selected items are declared
  in `.r.yaml` or created in `.init()`, so tables keep their shape before the
  results arrive. Visibility is declared in `.r.yaml` where jmvcore can
  evaluate it.
* Long `.run()` methods are split into private steps (summary, item pairs,
  completed data sets, intraclass correlations, plots, reproducibility).
* New regression tests: a group too small to analyse marks both group
  tables; cached results keep only what the report reads; the same analysis
  in Spanish, English and Spanish in one process.

# MokkenLab 0.1.0 (released 2026-11-04, DOI 10.5281/zenodo.23955263)

First public release, archived on Zenodo. The entries below describe the
work that led to it.

## Completing the independent audit

* **Statistical cache.** jamovi re-runs an analysis on every option change;
  mokken results are now cached per data and statistical options, so a
  cosmetic change (plot size, palette, report language) no longer recomputes
  them. Invariant item ordering of the 80 TROG items: 27 s on first run,
  about 3 s after a palette change. The cache is capped at 25 MB.
* **Reproducibility record** at the end of every analysis: MokkenLab, mokken
  and R versions, date, seeds, and the equivalent R code with the exact
  mokken calls (checked to reproduce the results in a clean R session).
* **Bootstrap stability of the AISP partition**: the selection is repeated on
  resamples of respondents (of whole clusters, with nested data), with the
  co-membership of every item pair, the share of samples that reproduce the
  whole partition, and a co-membership heat map.
* Negatively worded items listed under Items in every analysis.
* CI on Windows and macOS as well as Linux; actions/checkout v5.
* An entirely empty dataset is tested; licence metadata say GPL (>= 3), as
  every source header.

# MokkenLab 0.1.0 (development), after the independent audit of 2026-11-04

An independent review reproduced the numerical equivalence with mokken and the
test suite, and confirmed several problems. All confirmed ones are fixed and
pinned by `tests/testthat/test-audit.R`:

* **Conditional association** failed ("Not computable") with W indices off,
  the default: `check.ca()` returns a different structure in that case, now
  normalized.
* **Two-level item pairs** split item names at spaces; pairs are now built by
  position, so names with spaces are kept whole.
* **"Not evaluable" is never shown as "No violations"**: assumption checks
  have an explicit not-evaluable state, and the violation profile keeps it.
* **Key findings** now list every section that could not be computed and, in
  Model Assumptions, every check not run.
* **Automated Item Selection** with one lower bound now has a plot (Hi of
  every item within its scale); before, only the sequence mode had one.
* Interpretations made **conditional on the evidence**: a global H, high
  reliability or no flagged violation no longer read as proof of one
  attribute, of an invariant ordering or of local independence (Hemker et
  al., 1997, added for polytomous items).
* The **reversal row** is always shown (also "None"), and the two-level
  analysis states its design and flags very few subjects.
* Several completed data sets are labeled as a **sensitivity check, not
  pooled** inference.
* Weights for Guttman errors explain mokken's internal failure on tied item
  steps; range-preserving intervals are defined at H = 1; LCRC states how its
  number of classes was chosen; norm tables are labeled as sample statistics.
* `validation/mokken_equivalence.R` checks lengths, missing positions and
  finiteness, exits non-zero on any failure, and runs in CI on every push.

# MokkenLab 0.1.0 (development)

First version. Every exported function of mokken 3.1.2 is exposed in four
analyses, with teaching blocks, plain-language interpretation in English and
Spanish, and a shared, fully parameterized graphics layer.

* **Mokken Scale Analysis**: `coefH` (pairs, items, scale; standard errors;
  Wald-based and range-preserving intervals; by group; nested data), `coefZ`,
  `check.reliability`, `check.errors` (with G+ and O+ saved as columns),
  `check.bounds`, `check.norms`.
* **Automated Item Selection**: `aisp` with Mokken's procedure or the genetic
  algorithm (reproducible seed), one lower bound or a sequence, start sets,
  Hi tests and nested data.
* **Model Assumptions**: `check.monotonicity`, `check.iio` (MIIO, MSCPM, IT;
  estimated, listed, clustered or typed order), `check.restscore`,
  `check.pmatrix`, `check.ca`, with the plots of mokken rebuilt in ggplot and
  a violation profile.
* **Two-Level Mokken Scale Analysis**: `MLcoefH`, `MLcoefZ`, `ICC`,
  `MLweight`.
* Data handling shared by all analyses: listwise deletion or `twoway`
  imputation with several completed data sets, declared or observed score
  range, negatively worded items reversed as `recode`.
* Four bundled datasets from mokken: DS14, transitive reasoning, autonomy
  support and TROG.
* Known quirks of mokken 3.1.2 handled explicitly: `coefH` intervals with
  `nice.output = FALSE`, upper bounds outside [-1, 1] in `check.bounds`,
  result columns named after item positions, console output.
* `validation/mokken_equivalence.R`: 20 of 20 numerical checks against mokken
  pass. `tests/testthat/`: 112 expectations pass.
