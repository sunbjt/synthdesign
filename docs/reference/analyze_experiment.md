# Analyze a Completed Experiment Using a Frozen Design Configuration

Runs
[`coresynth::scm_fit()`](https://rdrr.io/pkg/coresynth/man/scm_fit.html),
statistical inference, and an automatic pre-period backdating
falsification check (using
[`coresynth::placebo_in_time()`](https://rdrr.io/pkg/coresynth/man/placebo_in_time.html)
for `scm` and pseudo-period refit for `sdid`/`gsc`/`mc`) on observed
post-experiment panel data while strictly enforcing the pre-registered
donor exclusions and estimator settings.

## Usage

``` r
analyze_experiment(
  observed_data,
  config,
  unit,
  time,
  outcome,
  treatment_start,
  n_boot = 200L
)
```

## Arguments

- observed_data:

  Long data.frame containing observed pre + post panel data.

- config:

  A `"sd_frozen_config"` object or path to an exported `.json` file.

- unit:

  Column name of unit ID.

- time:

  Column name of date/time.

- outcome:

  Column name of outcome KPI.

- treatment_start:

  First date/period of treatment (same type as `time` column).

- n_boot:

  Integer bootstrap/placebo replications for inference.

## Value

A list of class `"sd_analysis"` containing main effect, relative lift,
CI, p-value, backdating check, and the underlying `coresynth` fit
object.
