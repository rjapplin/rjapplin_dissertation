
# Errata and Clarifications

**Dissertation:** Applied Essays in Industrial Organization:
Pricing in Short-Term Rental Markets and Policy Implications
in Tobacco Consumption

**Author:** R. Jacob Applin  
**Institution:** University of Kentucky (2025)  
**Last updated:** December 15, 2026

[Original archived dissertation](https://uknowledge.uky.edu/economics_etds/71/)

## Purpose

This document maintains a record of corrections and
clarifications pertaining to my doctoral dissertation.

- **Errata** document identified errors in the original
  dissertation and their corresponding corrections.
- **Clarifications** provide additional context regarding
  methodological decisions, implementation details, or
  empirical findings.

Where applicable, entries discuss the implications for
the interpretation of the results and conclusions.

All page, section, table, and figure references correspond
to the original archived version of the dissertation.

---

## 1. Errata

### Chapter 1

No entries at this time.

### Chapter 2

#### Section 2.4.2 — Price Coefficients and Elasticities: Own-Price

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 123, beginning with the paragraph
"The trend in coefficients..." and extending through the
second sentence of the following paragraph.

**Description:** The first paragraph incorrectly describes
the reduced-form OLS price coefficient as statistically
insignificant. The coefficient is statistically significant,
as correctly indicated in Table 2.5. The second sentence
of the following paragraph incorrectly reports a coefficient
of 0.004. The correct coefficient is 0.087.

**Correction:** The sentence incorrectly describing
statistical significance should read:

> The basic, reduced-form OLS estimate of $\alpha$ is
> "wrong-signed" from a theoretical standpoint despite
> being statistically significant.

The sentence incorrectly reporting the coefficient should read:

> The estimate of $\alpha$ obtained by estimating (2.5)
> via OLS is a statistically significant positive value
> of 0.087.

**Implications:** These corrections do not alter the
substantive interpretation of the results. The positive
price coefficient remains inconsistent with theoretical
expectations, irrespective of its statistical significance.

#### Table 2.3 — Panel A: Leave-One-Out Results

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 136, average standard error row under
the $\hat{\alpha}$ column.

**Description:** Significance stars incorrectly appear
alongside the reported average standard error.

**Correction:** The significance stars accompanying the
standard error should be removed. The significance stars
accompanying the coefficient estimate are correct.

**Implications:** None. This is a formatting error and
does not affect the reported estimates or their interpretation.

#### Table 2.3 — Panel A: 50% Subsample Results

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 136, average standard error row under
the $\hat{\alpha}$ column.

**Description:** The average standard error is incorrectly
reported as `0.2.422`.

**Correction:** The correct average standard error is 2.422.

**Implications:** None. The reported significance level
is based on the correct standard error.

#### Table 2.4 — First-Stage Price Regression

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 136, standard errors for the Own Tax IV
and Other Category Tax IV.

**Description:** The reported standard errors for the two
tax instruments are 0.069 and 0.122, respectively. These
values incorrectly duplicate the corresponding coefficient
estimates.

**Correction:** The correct standard errors are as follows:

| Instrument | Reported S.E. | Correct S.E. |
| --- | ---: | ---: |
| Own Tax IV | 0.069 | 0.0024 |
| Other Category Tax IV | 0.122 | 0.0020 |

**Implications:** None. The reported significance levels
and accompanying discussion are based on the correct
standard errors.

#### Table 2.5 — Demand Estimates

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 137, Menthol coefficient under the
random coefficients (RC) specification.

**Description:** Three significance stars incorrectly
accompany the estimated Menthol coefficient. Given the
reported coefficient of 0.231 and standard error of 0.175,
the corresponding test statistic is approximately 1.32.
The coefficient is therefore not statistically significant
at conventional levels.

**Correction:** The significance stars accompanying this
coefficient should be removed. The reported coefficient
and standard error are correct.

**Implications:** This correction changes the reported
statistical significance of the Menthol coefficient.
However, the coefficient is not a parameter of primary
interest, and its statistical significance does not inform
the substantive conclusions of the chapter.

### Chapter 3

#### Section 3.2.1 — National E-Cigarette Tax Impact: Consumer Welfare

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 162, discussion of aggregate consumer
welfare under the national e-cigarette tax simulations.

**Description:** The discussion incorrectly reports
aggregate consumer welfare losses for traditional
cigarettes of $0.67 under the 1% ad valorem tax and
$5.60 under the $1 flat tax. The corresponding estimates
reported in Table 3.1 are correct.

**Correction:** The correct aggregate consumer welfare
losses for traditional cigarettes are as follows:

| Tax scenario | Reported loss in text | Correct loss |
| --- | ---: | ---: |
| 1% ad valorem | $0.67 | $13.482 |
| $1 flat tax | $5.60 | $149.439 |

Consequently, the statement that aggregate consumer
welfare losses are smaller for traditional cigarettes
than for e-cigarettes is incorrect. Aggregate consumer
welfare losses are larger for traditional cigarettes
under both tax scenarios.

**Implications:** This correction changes the interpretation
of the relative magnitudes of aggregate consumer welfare
losses across the two product categories. However, the
subsequent discussion of aggregate deadweight loss is
based on the correct estimates and is therefore unaffected.
The underlying estimation and simulation procedures
are unchanged.

#### Table 3.1 — The Estimated Impacts of a National E-Cigarette Tax

**Reporter:** Author, with assistance from ChatGPT  
**Date identified:** December 15, 2026  
**Location:** Page 169, government revenue under the
ad valorem tax for electronic cigarettes.

**Description:** Government revenue is incorrectly reported
as 69.120. Consequently, the sum of the reported changes
in total consumer welfare, total profit, and government
revenue is -21.348, rather than the correctly reported
change in deadweight loss of -21.269.

**Correction:** The correct government revenue estimate
is 69.199. With this correction, the reported components
satisfy the accounting identity in Equation (3.6):

$$
-5.344 - 85.124 + 69.199 = -21.269
$$

**Implications:** None. The reported deadweight loss is
correct, and the discrepancy in reported government
revenue is economically negligible.

---

## 2. Clarifications

### Chapter 1

#### Chapter 1 — LASSO Feature Selection

**Date added:** December 15, 2026

**Location:** Page 10, discussion of LASSO feature selection.

**Clarification:** Although the general regularization
objective presented in the dissertation accommodates both
$L_1$ and $L_2$ penalties, the empirical implementation
exclusively employs $L_1$ regularization (LASSO).

Specifically, the mixing parameter in `cv.glmnet()` is
fixed at $\alpha = 1$, with the regularization parameter
$\lambda$ selected via cross-validation using `lambda.min`.

This applies to both the nominal and real price feature
selection procedures.

**Implementation reference:** 
`09-11_fs/11_featureSelection.R`, lines 133–135 and 367–369.

**Implications:** None. This clarification makes explicit
the parameterization used in the original implementation.



#### Sample Construction — Price Percentile Restrictions

**Date added:** December 15, 2026

**Location:** Chapter 1, discussion of sample construction.

**Clarification:** The 10th and 90th percentile price
thresholds were calculated using a substantially broader
universe of listings than that used in the empirical
analysis, including markets not represented in the
estimation sample.

Percentiles were calculated across the pooled data,
without stratification by market or time period.
Consequently, a common set of price thresholds was
applied across markets and periods.

**Implications:** Although the thresholds were not
determined separately by market or period, the sample
restriction remains conditional on observed prices.
The estimated treatment effects should therefore be
interpreted in light of this sample restriction.




#### Sample Construction — Rating Restrictions

**Date added:** December 15, 2026

**Location:** Chapter 1, discussion of sample construction.

**Clarification:** The minimum rating restriction was
implemented at the listing level rather than the
individual observation level. Specifically, if a listing's
overall rating fell below 4 at any point during its
observed history, all observations associated with that
listing were excluded from the estimation sample.

The motivation for this restriction was that listings
with ratings below 4 represent a small and atypical
segment of the Airbnb market. Such listings exhibit
substantially different characteristics from those
of the broader listing population.

**Implications:** Because the restriction is based on
the entire observed history of a listing, sample
eligibility is not determined exclusively by
pre-treatment information. This represents a potential
source of sample selection. However, the restriction
affects only a small fraction of listings. The results
should be interpreted as pertaining to listings that
satisfy the minimum rating criterion throughout their
observed histories.


### Chapter 2


#### Interpretation of Subbagged Standard Errors

**Date added:** December 15, 2026

**Location:** Chapter 2, discussion of subbagging and Table 2.3.

**Clarification:** Two distinct measures of parameter
uncertainty are reported in Table 2.3. The average standard
error (Avg. S.E.) is the arithmetic mean of the estimated
standard errors obtained across individual subbagging
iterations. The subbagged standard error (Subbagged S.E.)
is the empirical standard deviation of the parameter
estimates obtained across those iterations.

The former summarizes estimation uncertainty within
individual iterations, whereas the latter characterizes
the sensitivity of parameter estimates to variation in
the composition of the estimation sample.

Neither measure should necessarily be interpreted as
a formally derived estimate of the sampling standard
error of the aggregated estimator. In particular, the
subbagged standard error is intended primarily as a
diagnostic measure of parameter stability across
subsamples.

**Implications:** This clarification concerns the
interpretation of the reported measures rather than
their computation. No changes to the reported numerical
results or underlying estimation procedures are required.


#### Distribution of Random Coefficient Estimates

**Date added:** December 15, 2026

**Location:** Chapter 2, discussion of subbagging and
random coefficient estimates.

**Clarification:** In addition to examining the aggregated
parameter estimates, I examined the empirical distribution
of the estimated random coefficient parameter, $\sigma_p$,
across the 100 individual subbagging iterations.

Although not presented in the original dissertation, this
distribution is provided below to offer additional context
for interpreting the near-zero aggregated estimate.

<p align="center">
  <img src="figures/rc_histogram.png"
       width="700"
       alt="Distribution of random coefficient estimates">
</p>

<p align="center">
  <em>Figure C2.1. Empirical distribution of random
  coefficient estimates across subbagging iterations.</em>
</p>

The individual parameter estimates are tightly concentrated
around zero, with all estimates falling within approximately
-0.0003 and 0.0004. Thus, the near-zero aggregated estimate
is not an artifact of averaging large positive and negative
parameter estimates.

**Implications:** The empirical distribution provides
additional support for the interpretation of the aggregated
estimate presented in the dissertation. While this does
not establish that the true population parameter is zero,
it demonstrates that the negligible magnitude of the
aggregated estimate is a feature shared by the individual
estimates rather than merely a consequence of aggregation.



#### Sensitivity to Instrument Selection and Sample Composition

**Date added:** December 15, 2026

**Location:** Page 119, discussion of sensitivity to
instrument selection.

**Clarification:** The sensitivity exercise described
in the dissertation involved 1,000 iterations, with
variation in both the composition of the estimation
sample and the selection of instruments. Each iteration
involved randomly sampling 10,000 markets and randomly
selecting a combination of instruments.

The discussion in the original dissertation focuses on
estimates falling between the 10th and 90th percentiles
of the resulting empirical distribution. The complete,
untrimmed distribution is presented below.

<p align="center">
  <img src="figures/iv_boxplot.png"
       width="700"
       alt="Untrimmed distribution of price coefficient estimates">
</p>

<p align="center">
  <em>Figure C2.2. Empirical distribution of price
  coefficient estimates across randomized estimation
  samples and instrument combinations, without trimming.</em>
</p>

The presence of extreme estimates motivates the focus
on the central portion of the distribution in the
original dissertation. Because both sample composition
and instrument selection vary across iterations, the
dispersion of the estimates cannot be attributed
exclusively to either source of variation.

**Implications:** This exercise is intended as a joint
sensitivity diagnostic rather than a formal test of
instrument validity. Although the central tendency of
the distribution is consistent with a negative price
coefficient, the exercise also illustrates the potential
for substantial estimation instability under certain
combinations of samples and instruments.

The supplementary figure provides a more complete
representation of the empirical distribution underlying
the discussion in the original dissertation.


### Chapter 3

No entries at this time.

---

## Revision History

| Date | Description |
| --- | --- |
| 2026-12-15 | Initial publication of errata and clarifications. |
