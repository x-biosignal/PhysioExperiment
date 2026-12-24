# Cohen's d Effect Size

Computes Cohen's d effect size for comparing two groups or conditions,
with confidence intervals and qualitative interpretation.

## Usage

``` r
cohensD(
  x,
  y,
  paired = FALSE,
  pooled = TRUE,
  conf_level = 0.95,
  correction = c("none", "hedges")
)
```

## Arguments

- x:

  Numeric vector for group 1 (or condition 1 if paired).

- y:

  Numeric vector for group 2 (or condition 2 if paired).

- paired:

  Logical; if TRUE, computes effect size for paired data using the SD of
  differences as the denominator.

- pooled:

  Logical; if TRUE (default), uses pooled SD as denominator. If FALSE,
  uses the SD of `y` (Glass's delta, treating y as control). Ignored
  when `paired = TRUE`.

- conf_level:

  Two-sided confidence level, between zero and one.

- correction:

  Use `"hedges"` to correct small-sample bias in the point estimate
  using the exact gamma ratio. The default returns uncorrected d.

## Value

A list with components:

- d:

  Standardized mean difference, optionally bias corrected

- n_x, n_y:

  Number of retained observations in each group

- conf_level, correction:

  Requested confidence level and correction

- ci_lower:

  Lower confidence limit for the population effect

- ci_upper:

  Upper confidence limit for the population effect

- interpretation:

  Qualitative label: "negligible", "small", "medium", or "large"

## Details

For independent groups with `pooled = TRUE`, the pooled SD is:
\$\$SD\_{pooled} = \sqrt{\frac{(n_1 - 1) s_1^2 + (n_2 - 1) s_2^2}{n_1 +
n_2 - 2}}\$\$

Missing scores are omitted separately in independent groups, and by
complete pair when paired. Pairing is positional. A zero denominator
yields missing estimates and limits. The Hedges point estimate is
undefined with only one denominator degree of freedom.

The intervals invert the noncentral t distribution under independent
normal sampling with equal population variances, or normal within-pair
differences for paired data. The paired denominator is the SD of the
differences. Corrected and uncorrected estimates target the same
population parameter and therefore share the same confidence limits. For
Glass's delta, an approximate generalized confidence interval integrates
the independent treatment-mean t pivot over the control-standardized
interval, allowing different normal variances. None of these intervals
accounts for clustering or outcome-dependent dropout.

Interpretation thresholds follow Cohen (1988):

- \|d\| \< 0.2: negligible

- 0.2 \<= \|d\| \< 0.5: small

- 0.5 \<= \|d\| \< 0.8: medium

- \|d\| \>= 0.8: large

## References

Cohen J (1988). Statistical Power Analysis for the Behavioral Sciences.
Lawrence Erlbaum Associates.

## See also

[`etaSquared()`](https://x-biosignal.github.io/PhysioExperiment/reference/etaSquared.md)
for ANOVA-based effect sizes, `plotEffectSizeForest()` for forest plot
visualization of effect sizes.

## Examples

``` r
set.seed(42)
x <- rnorm(30, mean = 10, sd = 2)
y <- rnorm(30, mean = 8, sd = 2)
result <- cohensD(x, y)
result$d
#> [1] 1.02887
result$interpretation
#> [1] "large"
```
