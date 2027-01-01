# MokkenLab example datasets

Six datasets ship with the module. In jamovi they appear under
**File › Open › Data Library › Mokken Lab** once the module is installed.
Four come from the mokken R package (version 3.1.2, GPL ≥ 2, compatible
with MokkenLab's GPL-3); [`data-raw/prepare_dataset.R`](../data-raw/prepare_dataset.R)
rebuilds every file from it. Nothing is recoded, imputed or removed. The two
`mokkenlab_sim_*` files are simulated with a known answer, so the new
analyses of version 1.1.0 can be checked;
[`data-raw/simulate_datasets.R`](../data-raw/simulate_datasets.R) rebuilds
them (seed 20261225).

| File | Rows × columns | Use it for |
|---|---|---|
| `mokkenlab_ds14.csv` | 541 × 16 | Polytomous items (0-4), real missing data (two-way imputation), negatively worded items (Si1, Si3), two subscales (automated item selection), groups by sex |
| `mokkenlab_transreas.csv` | 425 × 13 | Dichotomous items (correlation bounds), groups by school grade |
| `mokkenlab_autonomy.csv` | 259 × 8 | Two-level data: students (raters) nested in 14 teachers (subjects) |
| `mokkenlab_sim_subscales.csv` | 500 × 16 | Theoretical subscales with a misassigned item, confirmatory DETECT, person fit, frequency weights, saved scores and norms |
| `mokkenlab_sim_personfit.csv` | 400 × 12 | Person fit on dichotomous items (Gnormed, U3, Ht) |
| `mokkenlab_trog.csv` | 210 × 80 | Clustered items: 20 clusters of four (a1-a4 ... t1-t4); invariant ordering of item clusters |

## `mokkenlab_ds14.csv`

The Type D Scale (DS14; Denollet, 2005): 14 items scored 0-4 measuring
negative affectivity (Na) and social inhibition (Si), plus `Male` (sex) and
`Age`. mokken marks the negatively worded items as `Si1*` and `Si3*`; the
asterisk is removed from the names here, so declare `Si1` and `Si3` under
**Negatively worded items**.

## `mokkenlab_transreas.csv`

Transitive reasoning tasks (Verweij et al., 1996; Sijtsma & Molenaar, 2002):
12 dichotomous items and `Grade` (school grade 2 to 6).

## `mokkenlab_autonomy.csv`

Autonomy support (Koopman et al., 2020): 259 students rated the autonomy
support of their teacher on seven items scored 1-5. `Teacher` identifies the
rated subject; use it as **Subject** in Two-Level Mokken Scale Analysis or as
the cluster variable elsewhere.

## `mokkenlab_trog.csv`

The Norwegian adaptation of the Test for Reception of Grammar (TROG; Bishop,
1979), first measurement of a developmental study (Brinchmann et al., 2019):
210 children, 80 dichotomous items in 20 clusters of four. It is the
clustered-item example of Koopman and Braeken for investigating the ordering
structure of a test: in **Model Assumptions**, tick Invariant item ordering,
untick Backward item selection and choose Item order **Fixed, clusters of
consecutive items** with 4 items per cluster.

## `mokkenlab_sim_subscales.csv`

Simulated from three correlated latent traits (r = .30) with a graded
logistic model: items `A1`-`A4`, `B1`-`B4` and `C1`-`C4`, scored 0-4. Two
traps are built in: **`B4` is generated from trait A**, not B, and **`C2` is
reversed** (declare it under Negatively worded items). Twenty respondents
answer at random; `aberrant` = 1 marks them. `weight` (1-3) is a frequency
weight and `sex` a grouping variable.

What to expect in **Theoretical Subscales** with A = A1-A4, B = B1-B4,
C = C1-C4 and C2 reversed (values from the 1.1.2 code):

- H: A ≈ .62 and C ≈ .59 (strong), B ≈ .42 (moderate), with minimum Hi in B
  of .18, which is item B4.
- Cross Hi: every item fits its subscale except `B4`, flagged "Below c;
  scales better with A" (Hi .64 with A, .18 with B).
- DETECT: theoretical partition ≈ 15.9 (ASSI .79, RATIO .77); the AISP
  partition reaches ≈ 20.5 with ASSI = RATIO = 1. AISP puts B4 in scale 1
  with the A items.
- Moving `B4` to subscale A makes the theoretical partition match AISP
  (DETECT ≈ 20.5, ASSI = RATIO = 1).
- Person fit in Mokken Scale Analysis on A1-A4 and B4 (487 respondents with
  a person-fit value). The Person fit table gives two fences; the
  interpretation and the key findings count respondents beyond the
  **Adjusted fence** only:

  | Statistic | Fence | Value | Respondents beyond | Of the 20 random responders |
  |---|---|---|---|---|
  | Gnormed | Tukey fence | 0.347 | 25 | 10 |
  | Gnormed | Adjusted fence | 0.575 | 9 | 4 |
  | U3 | Tukey fence | 0.318 | 19 | 11 |
  | U3 | Adjusted fence | 0.511 | 7 | 5 |

  The interpretation therefore reports Gnormed 9 and U3 7, and 10
  respondents beyond the Adjusted fence of at least one statistic. Ht has no
  value, because the items have five score categories. With five items many
  random patterns look consistent by chance, which is the honest limit of
  person fit on short scales.

## `mokkenlab_sim_personfit.csv`

Simulated from one trait with ten dichotomous items `D01`-`D10` of rising
difficulty. Fifteen respondents (`aberrant` = 1) keep their number-correct
score but pass the hardest items and fail the easiest ones (a reversed
Guttman pattern).

What to expect in **Mokken Scale Analysis** with all ten items and person fit
on (388 respondents with a person-fit value):

| Statistic | Fence | Value | Respondents beyond | Of the 15 reversed patterns |
|---|---|---|---|---|
| Gnormed | Tukey fence | 0.313 | 21 | 15 |
| Gnormed | Adjusted fence | 0.635 | 15 | 15 |
| U3 | Tukey fence | 0.323 | 20 | 15 |
| U3 | Adjusted fence | 0.722 | 15 | 15 |
| Ht (low values) | Tukey fence | 0.301 | 20 | 15 |
| Ht (low values) | Adjusted fence | −0.177 | 15 | 15 |

Beyond the Adjusted fence, the one the interpretation and the key findings
count, each statistic flags exactly the 15 reversed patterns. The Tukey
fence adds a few ordinary respondents. Ht of the reversed patterns is about
−0.8, against a median of about 0.71 for the rest. Respondents with all
items wrong or all right have no person-fit value.

## References

- Bishop, D. V. M. (1979). Comprehension in developmental language disorders. *Developmental Medicine & Child Neurology, 21*(2), 225–238. https://doi.org/10.1111/j.1469-8749.1979.tb01605.x
- Brinchmann, E. I., Braeken, J., & Lyster, S.-A. H. (2019). Is there a direct relation between the development of vocabulary and grammar? *Developmental Science, 22*(1), e12709. https://doi.org/10.1111/desc.12709
- Denollet, J. (2005). DS14: Standard assessment of negative affectivity, social inhibition, and Type D personality. *Psychosomatic Medicine, 67*(1), 89–97. https://doi.org/10.1097/01.psy.0000149256.81953.49
- Koopman, L., Zijlstra, B. J. H., & van der Ark, L. A. (2020). Standard errors of two-level scalability coefficients. *British Journal of Mathematical and Statistical Psychology, 73*(2), 213–236. https://doi.org/10.1111/bmsp.12174
- Sijtsma, K., & Molenaar, I. W. (2002). *Introduction to nonparametric item response theory*. Sage. https://doi.org/10.4135/9781412984676
- van der Ark, L. A., & Koopman, L. (2024). *mokken: Conducts Mokken scale analysis* (Version 3.1.2) [R package]. https://CRAN.R-project.org/package=mokken
- Verweij, A. C., Sijtsma, K., & Koops, W. (1996). A Mokken scale for transitive reasoning suited for longitudinal research. *International Journal of Behavioral Development, 19*(1), 219–238. https://doi.org/10.1177/016502549601900115
