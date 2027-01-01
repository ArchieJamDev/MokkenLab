<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/mokkenlab-logo-dark.svg">
    <img src="docs/logo/mokkenlab-logo.svg" alt="MokkenLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <a href="https://github.com/ArchieJamDev/MokkenLab/releases"><img src="https://img.shields.io/github/v/release/ArchieJamDev/MokkenLab?label=release&color=4A86E0" alt="Release"></a>
  <a href="https://doi.org/10.5281/zenodo.23955263"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.23955263.svg" alt="DOI (all versions, resolves to the latest)"></a>
  <img src="https://img.shields.io/badge/mokken-%E2%89%A5%203.1.2-E6AC40" alt="mokken ≥ 3.1.2">
  <img src="https://img.shields.io/badge/jamovi-%E2%89%A5%2028.14-4A86E0" alt="jamovi ≥ 28.14">
  <img src="https://img.shields.io/badge/jamovi%20Library-available-6B9DE8" alt="Available in the jamovi Library">
  <a href="https://github.com/ArchieJamDev/MokkenLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/MokkenLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
  <img src="https://komarev.com/ghpvc/?username=ArchieJamDev-MokkenLab&label=views&color=lightgrey&style=flat" alt="Views">
</p>

> **A jamovi module for Mokken scale analysis: do your items form a scale,
> which items belong together, and can you trust the order in which they
> measure the trait?**

MokkenLab brings the nonparametric item response theory of the
[mokken](https://CRAN.R-project.org/package=mokken) R package to
[jamovi](https://www.jamovi.org/), without writing a line of R. Like its
sibling modules [AssumptionsLab](https://github.com/ArchieJamDev/AssumptionsLab),
[FiabilityLab](https://github.com/ArchieJamDev/FiabilityLab),
[EGAnetLab](https://github.com/ArchieJamDev/EGAnetLab) and
[PLSsemLab](https://github.com/ArchieJamDev/PLSsemLab), it does not stop at the
numbers: every option in the menu explains what it does and when to choose it,
and every result comes with a plain-language interpretation, the evidence
behind it and the next step to take.

---

## Contents

- [Why MokkenLab?](#why-mokkenlab)
- [Screenshots](#screenshots)
- [Analyses](#analyses)
- [Coverage of mokken](#coverage-of-mokken)
- [Graphics](#graphics)
- [Supported Data](#supported-data)
- [Methodological Philosophy](#methodological-philosophy)
- [Installation](#installation)
- [Example Datasets](#example-datasets)
- [Validation and Testing](#validation-and-testing)
- [For Developers](#for-developers)
- [Roadmap](#roadmap)
- [Citation](#citation)
- [License & Author](#license--author)
- [Resumen en español](#resumen-en-español)

---

## Why MokkenLab?

Most scales are built on items that are ordinal, few in number and far from
normally distributed, yet are analysed with models that assume much more.
**Mokken scale analysis** (Mokken, 1971; Sijtsma & Molenaar, 2002) asks a
weaker and more honest question: do the items order respondents consistently
on one latent trait? It answers with scalability coefficients (*H*), checks
the assumptions that make sum scores meaningful (monotonicity, local
independence) and, under the double monotonicity model, whether the items
keep the same order of difficulty for every respondent (invariant item
ordering).

The mokken package implements all of this, but the decisions are many and
easy to get wrong: which lower bound for *H*, which confidence interval, how
to treat violations, when a scale is "strong" or merely "weak". MokkenLab puts
the whole toolkit in jamovi's point-and-click interface:

- **A menu of decisions, not a wall of defaults.** Lower bounds, confidence
  intervals, selection algorithms, minimum group sizes and every other choice
  is an explicit option, each with an explanatory paragraph.
- **Guidance with every table.** A key-findings summary at the top, a short
  guide before each result and a reading under each plot (shown with
  **Report Content › Help texts**) and an interpretation after it, in English or Spanish, following
  jamovi's own language setting.
- **Configurable item response function plots.** Monotonicity, invariant item
  ordering, rest-score and P-matrix plots in jamovi's own colour palette, with
  control over items, confidence bands, size and layout.
- **A reading under every plot.** Each plot says what it shows in your data
  (the weakest item, the respondents beyond a fence, the items with serious
  violations). With **Report Content › Help texts** on, a "How to read this
  plot" paragraph explains it first.
- **Native citations.** Every method-backed table cites its own source in
  jamovi's numbered reference format.

---

## Screenshots

<p align="center">
  <img src="docs/screenshots/demo.gif" width="100%" alt="MokkenLab demo">
</p>

<table width="100%">
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/scalability.png" width="100%" alt="Item scalability">
      <p><em>Item scalability with confidence intervals, with the Mokken Lab menu in jamovi</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/hij-heatmap.png" width="100%" alt="Item-pair scalability heat map">
      <p><em>Item-pair scalability (H<sub>ij</sub>): the two subscales of the DS14 show as two blocks</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" width="50%">
      <img src="docs/screenshots/guttman-errors.png" width="100%" alt="Guttman errors">
      <p><em>Guttman-error outliers with Tukey and skew-adjusted fences</em></p>
    </td>
    <td align="center" width="50%">
      <img src="docs/screenshots/norms.png" width="100%" alt="Norm statistics">
      <p><em>Percentile ranks of the total score with their uncertainty, and the applied interpretation</em></p>
    </td>
  </tr>
  <tr>
    <td align="center" colspan="2">
      <img src="docs/screenshots/two-level.png" width="50%" alt="Two-level Mokken scale analysis">
      <p><em>Two-level scalability: students (raters) nested in their teachers (subjects)</em></p>
    </td>
  </tr>
</table>

---

## Analyses

MokkenLab is organised as a menu of decisions. Each analysis is one entry in
the **Mokken Lab** menu, and each option inside it carries its own
explanation.

### Scaling

| Analysis | Question it answers | Status |
|---|---|---|
| **Mokken Scale Analysis** | How scalable are the item pairs (*H<sub>ij</sub>*), the items (*H<sub>i</sub>*) and the whole scale (*H*), with standard errors, Wald-based or range-preserving confidence intervals and tests against a lower bound, overall and by group? | ✅ 0.1.0 |
| **Reliability** | How reliable is the sum score (Molenaar-Sijtsma, alpha, lambda-2, LCRC)? | ✅ 0.1.0 (in Mokken Scale Analysis) |
| **Guttman-error outliers** | Which respondents answer far less consistently than the scale predicts? | ✅ 0.1.0 (in Mokken Scale Analysis) |
| **Bounds and norms** | What are the bounds of *H* for dichotomous items, and the norm statistics of the sum score with standard errors? | ✅ 0.1.0 (in Mokken Scale Analysis) |
| **Theoretical Subscales** | Does the structure you define hold: *H*, reliability and monotonicity per subscale, the scalability of every item with every subscale (misassigned and possibly reversed items flagged), scalability between subscales, confirmatory DETECT with ASSI and RATIO, and agreement with AISP? Subscale totals can be saved as new variables. | ✅ 1.1.0 |
| **Person fit** | Which respondents answer against the item ordering (normed Guttman errors, U3 and *H<sup>T</sup>*, with skew-adjusted fences)? The values, the total score, z, stanine and percentile rank can be saved as new variables. | ✅ 1.1.0 (in Mokken Scale Analysis) |
| **Automated Item Selection** (AISP) | Into how many Mokken scales do the items split, with Mokken's procedure or a genetic algorithm, at one lower bound or across a sequence of them, and how stable is that partition over bootstrap resamples? | ✅ 0.1.0 |

### Model fit

| Analysis | Question it answers | Status |
|---|---|---|
| **Monotonicity** | Does the probability of endorsing each item rise with the rest score? | ✅ 0.1.0 (in Model Assumptions) |
| **Invariant item ordering** | Do the items keep the same order of difficulty for every respondent (MIIO, MSCPM or IT, with backward item selection; estimated, listed, clustered or typed item order, as in the TROG example)? | ✅ 0.1.0 (in Model Assumptions) |
| **Nonintersection** | Do item step response functions cross (rest-score and P-matrix methods)? | ✅ 0.1.0 (in Model Assumptions) |
| **Local independence** | Are some item pairs more related than one trait explains (conditional association)? | ✅ 0.1.0 (in Model Assumptions) |

### Two-level data

| Analysis | Question it answers | Status |
|---|---|---|
| **Two-Level Mokken Scale Analysis** | With raters nested in subjects (students rating their teacher), how scalable are the items within and between subjects, and what is their ratio (with intervals, tests, covariance matrices, intraclass correlations and weights for Guttman errors)? | ✅ 0.1.0 |

---

## Coverage of mokken

Every exported function of mokken 3.1.2, and every argument of each, is
exposed in one of the four analyses, except where a stated reason prevents it.

| mokken | Analysis | Arguments exposed |
|---|---|---|
| `coefH` | Mokken Scale Analysis | `se`, `ci`, `type.ci`, `group.var`, `level.two.var`, `results` |
| `coefZ` | Mokken Scale Analysis | `lowerbound`, `type.z`, `level.two.var` |
| `check.reliability` | Mokken Scale Analysis | `MS`, `alpha`, `lambda.2`, `LCRC`, `nclass`, `irc` |
| `check.errors` | Mokken Scale Analysis | `returnGplus`, `returnOplus` (G+ and O+ can be saved as columns) |
| `check.bounds` | Mokken Scale Analysis | `quant`, `lower`, `upper` |
| `check.norms` | Mokken Scale Analysis | mean, SD, standard scores, stanines, percentile ranks |
| `twoway`, `recode` | every analysis | `nCompletedDataSets`, `minX`, `maxX`, `seed`; `items`, `values` |
| `aisp` | Automated Item Selection | `lowerbound` (single or sequence), `search`, `alpha`, `StartSet`, `popsize`, `maxgens`, `pxover`, `pmutation`, `type.z`, `test.Hi`, `level.two.var` |
| `check.monotonicity` | Model Assumptions | `minvi`, `minsize`, `level.two.var` |
| `check.iio` | Model Assumptions | `method`, `minvi`, `minsize`, `alpha`, `item.selection`, `fixed.item.order`, `level.two.var` |
| `check.restscore` | Model Assumptions | `minvi`, `minsize` |
| `check.pmatrix` | Model Assumptions | `minvi` |
| `check.ca` | Model Assumptions | `Windex`, `MINSIZE`, `NWEIGHTOPTION`, `COVWEIGHTOPTION`, `MINGROUP` |
| `plot` methods | Model Assumptions | `items`, `item.pairs`, `curves`, `pmatrix`, `ci`, `alpha`, `transparancy`, `color` |
| `MLcoefH` | Two-Level Mokken Scale Analysis | `subject`, `se`, `ci`, `type.ci`, `weigh.props`, `cov.mat` |
| `MLcoefZ` | Two-Level Mokken Scale Analysis | `lowerbound`, `type.z` |
| `ICC` | Two-Level Mokken Scale Analysis | item and scale ICC with F test |
| `MLweight` | Two-Level Mokken Scale Analysis | `minx`, `maxx`, for every item pair |

Not exposed, by design: `aisp(search = "extended")` (an unfinished stub in
mokken 3.1.2 that fails on any data), `verbose` (console progress only), the
`ask` argument of the plot methods (jamovi shows every panel at once) and
`fixed.itemstep.order` / `itemstep.order` (a matrix of item-step ranks that
cannot be typed in an option panel; mokken's default is used). See
[ARCHITECTURE.md §14](ARCHITECTURE.md).

---

## Graphics

Sixteen plots, all rebuilt in ggplot from mokken's own result matrices so
they follow jamovi's theme and survive export: item scalability with
intervals, the *H<sub>ij</sub>* heat map, *H<sub>i</sub>* by group,
Guttman-error distributions with their fences, the percentile-rank curve with
its band, item scalability within each selected scale, the bootstrap
co-membership of item pairs, the partition across
lower bounds, the violation profile (crit, with items that could not be
evaluated marked as such, and the 40/80 zones), item response functions (IRF
and ISRFs), item pairs for invariant item ordering and the rest-score method,
the P-matrix, within and between two-level scalability, the distributions of
the person-fit statistics and the scalability of every item with every
subscale. Under each plot a block says what it shows in the data; with
**Help texts** on, a "How to read this plot" paragraph explains it first. The item scalability plot and the violation
profile can highlight significant results in a colour chosen in the option
panel (jamovi 28.14 colour picker).


Every plot responds to one shared **Plot settings** box: width and height (or
automatic, scaled to the number of panels), point size, line width, panels
per row, legend position, x-axis label angle, y-axis range (full theoretical
range or fitted to the data) and value labels. Colours follow the theme and
palette chosen in jamovi's own settings, so every module's plots match.
Response-function plots add confidence bands with their own significance level
and opacity.

---

## Supported Data

MokkenLab analyses **items measured on the same respondents** (or, for
two-level analysis, items rated by several raters about the same subject):

| Item type | Examples |
|---|---|
| **Dichotomous** | Right/wrong test items, yes/no symptoms |
| **Polytomous ordinal** | Likert items, rating scales |

Negatively worded items are reversed inside the analysis: the list sits right
under **Items** in every analysis, and the summary table always states which
items were reversed, or "None" with a reminder to confirm the scoring
direction. Missing values are handled by an explicit option (listwise
deletion or two-way imputation) rather than silently.

---

## Methodological Philosophy

1. **Decisions, not defaults.** Every choice is visible and explained; the
   module never hides a decision from the user.
2. **Evidence over a single coefficient.** An *H* above 0.3 is a claim that
   needs support: confidence intervals, assumption checks and item ordering.
3. **Explain, then report.** Guides before results, interpretations after,
   in the language jamovi is set to.
4. **Fidelity to mokken.** MokkenLab calls the mokken package; it does not
   reimplement it.
5. **Transparent failure.** When something cannot be computed, the output
   says what and why, instead of silently dropping it.

---

## Installation

MokkenLab is in the official jamovi Library. In jamovi, open
**Modules** (the **+** at the right of the Analyses ribbon) › **jamovi
library**, find **MokkenLab** and click **Install**. The Library may carry
an earlier version than the latest release on GitHub (from 1.1.0 on, MokkenLab
requires jamovi 28.14 or later; jamovi 2.7 users keep 1.0.5); the
[release notes](NEWS.md) list what changed in each version.

### From source (any system)

To build the development version yourself:

```r
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cran.r-project.org"))
jmvtools::install()   # from the repository root, with jamovi installed
```

The **Mokken Lab** menu then appears in jamovi's Analyses ribbon.

---

## Example Datasets

MokkenLab ships four public datasets from the mokken package and two simulated
datasets with a known answer. Open them from
jamovi's **⋮** → **Open** → **Data Library** → **Mokken Lab**.

| Dataset | What it lets you try |
|---|---|
| **Type D Scale DS14** (n = 541) | Fourteen 5-point items, two negatively worded, with real missing data, sex and age: scalability, AISP, groups |
| **Transitive reasoning** (n = 425) | Twelve dichotomous tasks across five school grades: bounds for dichotomous items, monotonicity, IIO |
| **Autonomy support** (259 students rating 14 teachers) | Seven 5-point items with students nested in teachers: two-level scalability |
| **Test for Reception of Grammar TROG** (n = 210) | Eighty dichotomous items in 20 clusters of four: the ordering structure of a long test |
| **Simulated subscales with one misassigned item** (n = 500) | Twelve 5-point items in three subscales, one item that belongs elsewhere, one reversed item, 20 random responders and a frequency weight: Theoretical Subscales and person fit, with the expected results in [data/README.md](data/README.md) |
| **Simulated dichotomous person fit** (n = 400) | Ten dichotomous items and 15 reversed Guttman patterns: Gnormed, U3 and *H<sup>T</sup>* |

---

## Validation and Testing

- [`validation/mokken_equivalence.R`](validation/mokken_equivalence.R) checks
  that every number MokkenLab reports equals the one mokken returns for the
  same data: 20 of 20 checks pass
  ([results](validation/mokken_equivalence_results.csv)), including the
  confidence intervals MokkenLab computes itself, which agree with mokken's
  printed ones to its three printed decimals. It runs in CI on every push and
  fails the build on any mismatch.
- [`tests/testthat/`](tests/testthat) exercises every analysis on
  pathological input (constant, empty and non-integer items, accented names,
  missing values, tiny samples), every option and every plot setting, plus
  regression tests for every confirmed finding of an independent audit: more
  than 850 expectations, all passing. The new person-fit statistics and
  confirmatory DETECT are checked against brute-force definitions, mokken and
  sirt. The CI workflow runs them on Linux, Windows and
  macOS.
- Every analysis ends with a **reproducibility record**: software versions,
  seeds and the equivalent R code with the exact mokken calls, checked to
  reproduce the results in a clean R session.
- mokken results are **cached** per data and statistical options, so cosmetic
  changes (plot size, labels, guides) do not recompute them.

---

## For Developers

```r
jmvtools::prepare()   # regenerate .h.R files from the YAML
jmvtools::install()   # build and install into jamovi
```

`data-raw/prepare_dataset.R` rebuilds the bundled datasets from the mokken
package.

---

## Roadmap

| Phase | Content | Status |
|---|---|---|
| 0 | Platform, Mokken Scale Analysis, AISP, Model Assumptions, datasets, icon | ✅ Done |
| 1 | Two-Level Mokken Scale Analysis | ✅ Done |
| 2 | Test suite and CI, validation against direct mokken calls | ✅ Done |
| 3 | Documentation (bibliography, architecture) | ✅ Done |
| 4 | First release, v0.1.0, archived in Zenodo (DOI of all versions [10.5281/zenodo.23955263](https://doi.org/10.5281/zenodo.23955263)) | ✅ Done |
| 5 | Version 1.0.0, after the jamovi Library review, with Zenodo DOI [10.5281/zenodo.24119065](https://doi.org/10.5281/zenodo.24119065) | ✅ Done |
| 6 | Version 1.0.1, after the second jamovi audit, with Zenodo DOI [10.5281/zenodo.24305198](https://doi.org/10.5281/zenodo.24305198) | ✅ Done |
| 7 | Version 1.0.2, after the jamovi audit of 1.0.1, with Zenodo DOI [10.5281/zenodo.24339275](https://doi.org/10.5281/zenodo.24339275) | ✅ Done |
| 8 | Version 1.0.3, plot readability and the direction of the P-matrix plot, with Zenodo DOI [10.5281/zenodo.24406603](https://doi.org/10.5281/zenodo.24406603) | ✅ Done |
| 9 | Version 1.0.4, wording fixes from the jamovi audit of 1.0.3, with Zenodo DOI [10.5281/zenodo.24441938](https://doi.org/10.5281/zenodo.24441938) | ✅ Done |
| 10 | Published in the jamovi Library (from version 1.0.1) | ✅ Done |
| 11 | Version 1.0.4 accepted for the jamovi Library (2026-11-28) | ✅ Done |
| 12 | Ribbon icon for the *Mokken Lab* menu (`jamovi/icons/mokkenlab.svg`), declared with `menuIcons:` in `jamovi/0000.yaml` | ✅ Done |
| 13 | Version 1.0.5, icon cleanup from the jamovi audit of 1.0.4 (single icon route through `menuIcons:`), with Zenodo DOI [10.5281/zenodo.24648390](https://doi.org/10.5281/zenodo.24648390) | ✅ Done |
| 14 | Version 1.0.5 accepted for the jamovi Library (2026-11-29) | ✅ Done |
| 15 | Version 1.1.0 (requires jamovi 28.14 or later): theoretical subscales with confirmatory DETECT, person fit (Gnormed, U3, Ht), scores and norms as new variables, colour for significant results, simulated example datasets and a reading under every plot, with Zenodo DOI [10.5281/zenodo.25642423](https://doi.org/10.5281/zenodo.25642423) | ✅ Done |
| 16 | Version 1.1.1, fixes from the jamovi audit of 1.1.0 (medcouple with tied values in the person-fit fences, Person fit rows laid out in advance, Save box, Help texts also for the plot readings), with Zenodo DOI [10.5281/zenodo.25829871](https://doi.org/10.5281/zenodo.25829871) | ✅ Done |
| 17 | Version 1.1.1 accepted for the jamovi Library (2027-01-01) | ✅ Done |
| 18 | Version 1.1.2, fixes from the jamovi audit of 1.1.1 (saved columns and plots follow the grouping and cluster variables, Ht notice only for the saved column, both person-fit fences in the example data guide), with Zenodo DOI [10.5281/zenodo.25867266](https://doi.org/10.5281/zenodo.25867266) | ✅ Done |

---

## Citation

If you use MokkenLab in your research, please cite the module and the mokken
package. Every release is archived in Zenodo. The DOI
[10.5281/zenodo.23955263](https://doi.org/10.5281/zenodo.23955263) covers all
versions and always resolves to the latest one; each version also has its own
DOI, listed on the Zenodo page. Version 1.1.2 is
[10.5281/zenodo.25867266](https://doi.org/10.5281/zenodo.25867266).

> Chacón Chacón, A. D. L. (2027). *MokkenLab: A jamovi module for Mokken
> scale analysis* (Version 1.1.2) [Computer software]. Zenodo.
> https://doi.org/10.5281/zenodo.23955263

> van der Ark, L. A. (2012). New developments in Mokken scale analysis in R.
> *Journal of Statistical Software, 48*(5), 1–27.
> https://doi.org/10.18637/jss.v048.i05

---

## License & Author

MokkenLab is released under the [GNU General Public License v3.0](LICENSE).

**Arquímedes De León Chacón Chacón**: Psychologist · Data Scientist ·
Research Methodologist. Project Founder and Lead Developer.
Universidad Católica Andrés Bello (UCAB), Caracas, Venezuela.
[ORCID](https://orcid.org/0000-0002-7014-7513)

Copyright © 2026 Arquímedes De León Chacón Chacón

---

## Resumen en español

**MokkenLab** es un módulo de jamovi para el análisis de escalas de Mokken
(teoría de respuesta al ítem no paramétrica) basado en el paquete de R
mokken. Permite estimar los coeficientes de escalabilidad (*H<sub>ij</sub>*,
*H<sub>i</sub>* y *H*) con errores estándar, intervalos de confianza y
pruebas frente a un límite inferior; seleccionar automáticamente los ítems en
escalas (procedimiento de Mokken o algoritmo genético); comprobar la
monotonicidad, el orden invariante de los ítems, la no intersección y la
independencia local; y obtener la fiabilidad, los casos atípicos por errores
de Guttman, los límites para ítems dicotómicos y las normas del puntaje
total. También incluye el análisis de Mokken de dos niveles (evaluadores
anidados en sujetos) y, desde la versión 1.1.0, el análisis de subescalas
teóricas definidas por el usuario (con DETECT confirmatorio y comparación con
AISP) y el ajuste de personas (Gnormed, U3 y H<sup>T</sup>), con la puntuación
total, sus normas y los índices de ajuste guardables como variables nuevas.
La versión 1.1.0 requiere jamovi 28.14 o posterior; quien siga en jamovi 2.7
conserva la 1.0.5 de la biblioteca de jamovi. Cada función del paquete mokken y cada uno de sus
argumentos está disponible, y cada número coincide con el que devuelve
mokken (validation/).

Trabaja con ítems dicotómicos y politómicos ordinales. Cada opción del menú
incluye un párrafo que explica qué hace y cuándo conviene elegirla, y los
resultados se acompañan de un resumen de hallazgos, guías e interpretaciones
en español o inglés, según el idioma configurado en jamovi. Sus dieciséis
gráficos, cada uno con un bloque que explica cómo leerlo y qué muestra en los
datos, se parametrizan desde una misma caja de ajustes (tamaño, puntos,
líneas, paneles, leyenda, ejes, rango y etiquetas) y usan la paleta de
jamovi. Incluye cuatro conjuntos de datos públicos del paquete mokken y dos
simulados con resultados conocidos para practicar.
