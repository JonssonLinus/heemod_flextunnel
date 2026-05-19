<!-- badges: start -->
[![R-CMD-check](https://github.com/JonssonLinus/heemod_flextunnel/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JonssonLinus/heemod_flextunnel/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

# heemod - Health Economic Evaluation MODelling

Markov Models for Health Economic Evaluations. An implementation of the modelling and reporting features described in reference textbooks and guidelines: deterministic and probabilistic sensitivity analysis, heterogeneity analysis, time dependency on state-time and model-time (semi-Markov and non-homogeneous Markov models), etc.

## Grouped Tunnel State Branch

This repository currently contains a feature branch extending the original
`heemod` package with support for grouped tunnel states.

Fork repository:
<https://github.com/JonssonLinus/heemod_flextunnel>

In standard `state_time` tunnel expansion, the state-time counter resets each
time an individual enters a new state. The grouped tunnel extension adds a way
to keep a shared counter running across several designated states. This is
useful when several model states belong to the same broader tunnel process and
time spent moving between those states should still count toward a single
tunnel duration.

The added functionality is exposed through:

* `define_tunnel_groups()` to declare sets of states that share a tunnel
  counter.
* `run_model(..., tunnel_groups = ..., tunnel_time_limit = ...)` to evaluate a
  model with grouped tunnel-state behavior.
* `tunnel_time`, a new model variable that behaves like a shared tunnel counter
  within each defined group.

When `tunnel_groups = NULL`, `run_model()` keeps the original `heemod`
behavior. Existing models therefore continue to run unchanged.

Example:

```r
groups <- define_tunnel_groups(
  progression = c("A", "B", "C")
)

res <- run_model(
  strat,
  parameters = define_parameters(...),
  init = c(A = 1000, B = 0, C = 0, D = 0),
  cycles = 20,
  cost = cost,
  effect = qalys,
  tunnel_groups = groups,
  tunnel_time_limit = c(progression = 10)
)
```

In that setup, transitions between `A`, `B`, and `C` do not reset the grouped
counter; `tunnel_time` continues until the patient leaves the group.

You can install:

* the latest released version from CRAN with:

```r
install.packages("heemod")
```

* the latest development version from github with:

```r
devtools::install_github("JonssonLinus/heemod_flextunnel")
```

* `heemod` can be cited with:

Filipović-Pierucci A, Zarca K and Durand-Zaleski I (2017).
[“Markov Models for Health Economic Evaluation: The R
Package heemod.”](https://arxiv.org/abs/1702.03252) *ArXiv e-prints*. R package version
0.8.0, 1702.03252

## Features

Main features:

* Accounting for time-dependency: 
  * For both model time and state time.
  * Time-varying transition probabilities.
  * Time-varying values attached to states.
* Probabilistic uncertainty analysis (PSA). 
  * With correlated resampling.
  * Covariance analysis for PSA.
  * Expected value of perfect information (EVPI).
* Deterministic sensitivity analysis (DSA).

Other features:

* Multiple state membership correction methods (life-table, custom method, etc.).
* Demographic analysis to compute population-level results.
* Heterogeneity analysis.
* Parallel computing support.
* Features for budget impact analysis.
* Interface with [SAVI](https://savi.shef.ac.uk/SAVI) and [BCEA](https://gianluca.statistica.it/software/bcea/).

Most of the analyses presented in [Decision Modelling for Health Economic Evaluation](https://global.oup.com/academic/product/decision-modelling-for-health-economic-evaluation-9780198526629) can be performed with `heemod`. See the *Reproducing Exact Results from DMHEE* vignette for an exact reproduction of the analyses from the book.

## Learning heemod

To get started read the *An Introduction to* `heemod` vignette. Specific analysis examples (mostly inspired from [Decision Modelling for Health Economic Evaluation](https://global.oup.com/academic/product/decision-modelling-for-health-economic-evaluation-9780198526629)) can be found in the package vignettes.

## Devs

Kevin Zarca and Antoine Filipović-Pierucci.

## Contributors

* [Matthew Wiener](https://github.com/MattWiener)
* [Zdenek Kabat](https://github.com/zkabat)
* [Vojtech Filipec](https://github.com/vojtech-filipec)
* [Jordan Amdahl](https://github.com/jrdnmdhl)
* [Yonatan Carranza Alarcon](https://github.com/salmuz)
* [Vince Daniels](https://github.com/daniels4321)
