# survlearning

An R interface for fitting, tuning, predicting, and evaluating statistical
learning models for right-censored survival and reliability data.

The same formula and workflow cover reference models, penalized regression,
survival forests, boosting, censored support vector regression, and neural
survival models. Predictions distinguish risk scores from survival probabilities
and median times. Preprocessing is learned within each training sample.

## Installation

Install the published version from [CRAN](https://CRAN.R-project.org/package=survlearning):

```r
install.packages("survlearning")
```

To use version 0.3.8 from this repository, download the
[checked source archive](artifacts/survlearning_0.3.8.tar.gz) and run:

```r
install.packages("remotes")
remotes::install_local("survlearning_0.3.8.tar.gz", dependencies = NA)
```

R 4.3.0 or later is required. Both installation methods include the modeling
engines and numerical solvers as required dependencies. After installation, all
supported methods are available without additional package-installation steps.
The initial download includes these dependencies and their own requirements;
source installations may also require a compiler toolchain. Fitting functions
do not install software or download data. Neural Cox fitting needs neither
Torch nor Python.

Base R's `install.packages(..., repos = NULL)` installs a local archive but does
not download its missing dependencies. RSF, Royston-Parmar and Gehan penalized
AFT fitting are integrated. The original `randomForestSRC`, `flexsurv`, `penAFT`
and `survivalsvm` packages are used only for independent reference tests, not
for fitting or prediction. Source builds require a C/C++ compiler; OpenMP is
optional. Included upstream-derived code is credited in `inst/COPYRIGHTS`.

## Fit and predict

```r
library(survlearning)

d <- survival::veteran
set.seed(2026)
index <- sample(seq_len(nrow(d)), 100)
train <- d[index, ]
test <- d[-index, ]
f <- Surv(time, status) ~ age + karno

fit <- surv_fit(f, train, method = "aft")
summary(fit)
surv_score(fit, test)  # Harrell's concordance index

new_items <- data.frame(age = c(55, 65), karno = c(80, 60))
surv_predict(fit, new_items, type = "risk")
surv_predict(fit, new_items, type = "time")  # conditional median
surv_predict(fit, new_items, type = "survival", times = c(30, 60, 90))
```

Larger risk scores always indicate earlier failure, but their scales remain
method-specific. A risk score is not a failure probability. Use `surv_methods()`
to inspect available engines and prediction types, and
`surv_parameters("aft")` to inspect a method's named parameters.

## Tune and validate

```r
splits <- surv_resamples(f, train, folds = 3, seed = 10)
tuned <- surv_tune(f, train, method = "aft",
  grid = list(distribution = c("weibull", "lognormal")), resamples = splits)
tuned$results
surv_evaluate(tuned, test)

validation <- surv_validate(f, train, methods = c("km", "cox", "aft"),
  grids = list(aft = list(distribution = c("weibull", "lognormal"))),
  resamples = splits, inner_folds = 3, metric = "harrell")
validation$summary
```

The external test sample is not used for parameter selection. A `NULL` grid
evaluates one fixed configuration. Stratified, grouped, and forward-temporal
resampling plans are supported; nested tuning currently requires stratified
outer plans. For grouped or temporal validation use prespecified settings with
`tune = FALSE`. Temporal partitions still require an appropriate definition of
when predictors and outcomes become available.

For parallel tuning, supply `workers = 2`. Add `checkpoint = "my-search"` and
an explicit `seed` to resume an identical search. A checkpoint belongs to one
live search; changed data, settings, or software versions invalidate it.
Workers duplicate data and may increase memory requirements.

## Survival SVM objectives

The package includes `svm_rank`, `svm_hybrid`, and `svm_ipcw`. The original
`svm` identifier retains censored absolute-loss regression. Each new objective
supports linear and exact additive kernels, without subsampling, Python,
Torch or new dependencies. Ranking uses all strictly time-ordered comparable
pairs without allocating their pair matrix.

```r
ranking <- surv_tune(f, train, method = "svm_rank",
  grid = list(kernel = c("linear", "additive"), lambda = c(0.001, 0.01, 0.1)),
  folds = 3, seed = 104)
surv_predict(ranking, test, type = "risk")
```

`svm_hybrid` combines squared ranking and censored-regression losses through
`rank_weight`. `svm_ipcw` requires an explicit `horizon` and valid censoring
weights for a restricted response. At `epsilon = 0` its squared loss gives
weighted kernel ridge regression. All three expose risk scores only.
See `vignette("svm-learning", package = "survlearning")` for the objectives,
support assumptions, numerical checks and complete examples. None is claimed
to dominate other survival learners or identify an unobserved lifetime tail.

## Evaluate predictions

```r
evaluation <- surv_evaluate(fit, test,
  metrics = c("harrell", "uno", "auc", "brier", "ibs"),
  times = c(30, 60, 90), tau = 90)
evaluation
plot(evaluation, metric = "brier")
surv_calibrate(fit, test, times = 60, groups = 4)
surv_order(fit, test, times = c(30, 60, 90))

censoring <- surv_censor_fit(f, train, method = "cox")
surv_evaluate(fit, test, metrics = c("ipcw_c", "auc", "brier"),
  times = 60, tau = 60, censoring_model = censoring)
```

At each time, `surv_order()` compares the AUC of the usual score with the
AUC of the predicted event probability. The difference is the credit gained
minus the credit lost on the same weighted case-control pairs. Large gains
and losses can cancel. For predictions from other software, supply the two
predictions, case indicators and weights to `surv_order_pairs()`. Neither
comparison assesses calibration.

Marginal censoring weights use the training outcomes by default. Conditional
Cox or stratified-KM censoring models are also available. These evaluations
require suitable independent-censoring assumptions, transportability of the
censoring distribution, and positive support. Unsupported horizons and unstable
weights are diagnosed. `uno` uses marginal weights; `ipcw_c` supports conditional
ordered-pair concordance. Probability metrics require a method with survival
predictions. Bootstrap intervals condition on the fitted models and do not
include refitting or tuning uncertainty.

## How stable is model selection?

```r
s <- surv_stability(f, train, test, methods = c("cox", "aft"),
                    times = 60, B = 100, seed = 12, evaluate = TRUE)
s$selection
s$agreement
s$external
plot(s, type = "risk", row = 1)
```

Each draw resamples development subjects, repeats cross-validation and
refits the selected models. Copies of a subject stay in the same fold.
Use named configurations and `params` to include alternative tuning values.
`auc` ranks the usual scores, whereas `auc_probability` ranks event risks.
With the default `evaluate = FALSE`, prediction profiles need no outcomes.
With an independent test sample, `evaluate = TRUE` also separates the mean
test Brier score into the error of the average prediction and two terms
describing risk variation within and between selected configurations.
The prediction quantiles describe stability, not confidence limits for true risk.
Use a private `checkpoint` directory to extend a run and `workers` for parallel fits.

## Compare and combine models

```r
cox <- surv_fit(f, train, "cox")
surv_compare(list(cox = cox, aft = fit), test,
  reference = "cox", n_boot = 500, seed = 14)
surv_calibrate(fit, test, times = 60, type = "metrics",
  n_boot = 500, seed = 14)

stack <- surv_stack(f, train, methods = c("cox", "aft"),
  times = c(30, 60, 90), folds = 3, seed = 14)
stack$weights
surv_predict(stack, new_items, "survival", times = c(30, 60, 90))
```

Paired differences are model minus reference. Their intervals use the same
test-case resamples for all models and condition on the fitted event and
censoring models. Calibration intercept and slope have ideal values zero
and one; both account for censoring. Boundary probabilities or separation
can make these measures undefined and are reported explicitly.

Stacking combines survival curves, not arbitrary risk scores. Weights are
nonnegative, sum to one and remain fixed over time. They minimize OOF IPCW
Brier loss; supplied base-model grids are tuned inside each OOF training
sample. Final models use all training rows. The loss used to select weights
is not an independent performance estimate. Use a separate test sample.

## Interpretation and reliability

```r
surv_importance(fit, test, n_repeats = 5)
surv_ale(fit, test, variable = "age", bins = 8, type = "failure", time = 60)

remaining <- surv_reliability(fit, new_items, age = 10,
  horizons = c(30, 60), probs = c(.1, .5))
remaining$summary
remaining$quantiles
```

Importance and accumulated local effects describe predictive associations,
not causal effects. Reliability summaries condition on survival to the supplied
model time, holding covariates fixed. Restricted means stop at the requested
horizon; quantiles not reached on the prediction grid are returned as `NA`.

## Methods

| Method | Engine | Predictions |
| --- | --- | --- |
| `km` | survival | constant risk, survival |
| `aft` | survival | risk, median, survival |
| `cox`, `cox_spline` | survival | risk, survival |
| `aft_lasso`, `aft_ridge`, `aft_elasticnet` | integrated Gehan ADMM | risk |
| `cox_lasso`, `cox_ridge`, `cox_elasticnet` | glmnet | risk, survival |
| `tree` | rpart | risk |
| `rsf` | integrated RF-SRC core | risk, survival |
| `ranger` | ranger | risk, survival |
| `aorsf` | aorsf | risk, survival |
| `boosting` | gbm | risk |
| `coxboost` | CoxBoost | risk, survival |
| `xgboost_cox` | xgboost | risk, survival |
| `xgboost_aft` | xgboost | risk, median, survival |
| `mtlr` | MTLR | risk, survival |
| `svm` | native sparse primal; Clarabel or OSQP | risk |
| `svm_rank`, `svm_hybrid`, `svm_ipcw` | native pair evaluation and L-BFGS-B | risk |
| `flexsurv` | integrated Royston-Parmar | risk, survival |
| `neural_cox` | native R | risk, survival |
| `neural_discrete` | nnet | risk, survival |

The 26 identifiers include alternative penalties and engines, not 26 unrelated
statistical families. Penalized AFT uses Gehan loss. The `rpart` tree uses
exponential deviance. Neural Cox retains proportional hazards and supports
Efron and Breslow ties. Censored SVM uses linear or additive kernels and keeps
the complete training sample. Its exact sparse primal uses `clarabel` by default,
with `osqp` as an alternative. Additive ranges are fixed in training. A documented
training-fixed prediction resolution prevents numerical near ties from creating
artificial risk ordering. All supported solvers are installed with `survlearning`.

## Documentation

- [Sequential examples](inst/examples) illustrate fitting, evaluation, SVM,
  interpretation, and reliability predictions.
- [Vignettes](vignettes) explain the statistical conventions and workflows.
- [Article and replication material](paper) provide theory and a reliability
  application to hard-drive failure data.
- [Contribution guide](CONTRIBUTING.md) describes the adapter interface and tests.

The response is a single right-censored outcome with positive observed times.
Competing risks, left truncation, interval censoring, recurrent events,
time-varying covariates, and cure models are outside the current interface.
Nonparametric and semiparametric survival predictions are unavailable beyond
training follow-up; parametric extrapolation requires checking model assumptions.
Use `surv_diagnostics()` to inspect warnings and reported convergence status.

Maintainer: Pedro Luiz Ramos, Pontificia Universidad Catolica de Chile.
Original package code is licensed under GPL (>= 3). External engines retain
their authorship and licenses. Use `citation("survlearning")` for citation details.
