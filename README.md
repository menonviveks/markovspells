---
output: github_document
---

<!-- badges: start -->
<!-- badges: end -->

# markovspells

The goal of `markovspells` is to provide flexible tools for homogeneous and
time-inhomogeneous Markov-chain modelling of hydroclimatic state sequences.

The package is designed for rainfall, soil moisture, drought indices,
streamflow, irrigation status, and other discrete hydrological or agricultural
state variables. It supports custom static and dynamic thresholds, two or more
states, flexible spell definitions, and time-varying transition structures
across days, weeks, months, seasons, crop phases, or custom periods.

## Features

- Define hydroclimatic states using predefined labels, static thresholds,
  dynamic thresholds, custom expressions, quantiles, or multi-state rules.
- Fit homogeneous Markov chains of order 1, 2, and 3.
- Fit time-inhomogeneous Markov chains with transition probabilities varying
  by week, month, season, crop phase, or custom periods.
- Define custom crop calendars with user-specified crop names, phase names,
  phase durations, start dates, and end dates.
- Estimate wet, dry, and custom spell probabilities and spell lengths.
- Compare Markov models using log-likelihood, AIC, BIC, and state-prediction
  accuracy.
- Validate models using expanding-window or leave-one-year-out cross-validation.
- Simulate future state sequences and estimate prolonged dry or wet spell risk.
- Generate publication-quality heatmaps, transition plots, spell distributions,
  state rasters, and simulation plots.
- Export result tables and figures for reports, theses, and scientific
  publications.

## Installation

You can install the development version of `markovspells` from GitHub with:

```r
# install.packages("remotes")
remotes::install_github("YOUR_USERNAME/markovspells")
```

## Example: rainfall–AET states

This example classifies daily rainfall as wet or dry using actual
evapotranspiration (AET) as a dynamic threshold. A day is classified as wet
when rainfall is equal to or greater than AET; otherwise, it is classified as
dry.

```r
library(markovspells)

set.seed(123)

sample_rainfall <- data.frame(
  date = seq(
    as.Date("2020-06-01"),
    as.Date("2020-10-31"),
    by = "day"
  ),
  district = "Bankura",
  rainfall = pmax(
    0,
    rgamma(n = 153, shape = 0.8, scale = 12)
  ),
  aet = runif(n = 153, min = 2, max = 6)
)

states <- define_states(
  data = sample_rainfall,
  date = "date",
  variable = "rainfall",
  dynamic_variable = "aet",
  rule = "dynamic_threshold",
  comparison = ">=",
  labels = c("dry", "wet"),
  group = "district",
  time_unit = "day"
)

states
```

## Fit a homogeneous Markov chain

A homogeneous Markov chain assumes that transition probabilities remain
constant over time.

```r
model <- fit_homogeneous(
  states,
  order = 1
)

model

transition_matrix(model)
```

The resulting transition-probability matrix shows the probability of moving
from one state to another:

\[
P(S_{t+1}=j \mid S_t=i)
\]

For a two-state wet/dry sequence, the matrix contains:

- Dry-to-dry probability
- Dry-to-wet probability
- Wet-to-dry probability
- Wet-to-wet probability

## Visualise transitions

```r
plot_transitions(
  model,
  type = "heatmap"
)
```

## Define a custom crop calendar

The package supports any crop, any number of growth phases, and any phase
duration. The following example defines a medium-duration rice calendar with
six phases.

```r
rice_phases <- create_crop_phases(
  crop = "rice",
  variety = "medium_duration",
  sowing_date = as.Date("2026-06-01"),
  phase = c(
    "sowing",
    "transplanting",
    "vegetative_growth",
    "flowering",
    "grain_filling",
    "harvesting"
  ),
  duration = c(19, 20, 36, 26, 25, 27),
  duration_unit = "day"
)

rice_phases
```

The package automatically calculates the start and end dates of each phase
from the sowing date and phase durations.

## Fit a crop-phase Markov model

A time-inhomogeneous Markov chain allows transition probabilities to change
across crop growth phases. This is useful because moisture persistence and
drought risk can differ substantially between sowing, vegetative growth,
flowering, grain filling, and harvesting.

```r
crop_model <- fit_inhomogeneous(
  states,
  time_unit = "crop_phase",
  period = rice_phases,
  order = 1
)

crop_model
```

## Extract crop-phase transition matrices

```r
transition_matrix(
  crop_model,
  time_unit = "crop_phase",
  period = rice_phases
)
```

## Spell analysis

Spell analysis identifies consecutive runs of one or more user-defined states.
For example, a dry spell may include both `severe_dry` and `dry` states, while
a favourable spell may include `moderate` and `wet` states.

```r
spells <- define_spells(
  states,
  spell_states = list(
    dry = c("dry"),
    wet = c("wet")
  )
)

spell_summary <- summarise_spells(
  spells,
  time_unit = "crop_phase",
  period = rice_phases,
  group = "district"
)

spell_summary
```

## Expected spell length

For a first-order two-state Markov chain, expected spell length can be
estimated from state-persistence probabilities. For example, the expected
wet-spell length depends on the wet-to-wet transition probability, while the
expected dry-spell length depends on the dry-to-dry transition probability.

```r
expected_spell_length(
  crop_model,
  state = c("wet", "dry"),
  time_unit = "crop_phase",
  period = rice_phases
)
```

## Plot spell heatmaps

```r
plot_spell_heatmap(
  states,
  model = crop_model,
  time_unit = "crop_phase",
  period = rice_phases,
  metric = "expected_dry_length",
  group = "district"
)
```

## Compare Markov models

```r
models <- compare_markov(
  states,
  models = c(
    "homogeneous_1",
    "homogeneous_2",
    "homogeneous_3",
    "inhomogeneous_week",
    "inhomogeneous_month",
    "inhomogeneous_crop_phase"
  ),
  period = rice_phases,
  criterion = c("aic", "bic", "accuracy"),
  cross_validation = TRUE,
  cv_method = "expanding_window"
)

models
```

## Simulate future spell risk

```r
simulation <- simulate_spells(
  crop_model,
  n_sim = 1000,
  horizon = 153,
  time_unit = "crop_phase",
  period = rice_phases,
  start_date = as.Date("2027-06-01"),
  seed = 123
)

simulation
```

## Multi-state example

The package is not limited to wet and dry states. For example, rainfall can be
classified into five moisture regimes using a custom expression:

```r
multi_states <- define_states(
  data = sample_rainfall,
  date = "date",
  variable = "rainfall",
  dynamic_variable = "aet",
  rule = "custom_expression",
  expression = dplyr::case_when(
    rainfall < 0.5 * aet ~ "severe_dry",
    rainfall < aet ~ "dry",
    rainfall < 1.5 * aet ~ "moderate",
    rainfall < 3 * aet ~ "wet",
    TRUE ~ "excess"
  ),
  group = "district",
  time_unit = "day"
)

multi_states
```

## Roadmap

Planned features include:

- Multi-state homogeneous and time-inhomogeneous Markov-chain models.
- Higher-order time-inhomogeneous Markov chains.
- Bayesian transition-probability estimation.
- Covariate-dependent transition models.
- Advanced spell-risk metrics.
- Automated HTML, Word, and PDF reporting.
- Additional built-in crop calendars and agroclimatic examples.

## Citation

If you use `markovspells`, please cite the package and the underlying research
where appropriate.

```r
citation("markovspells")
```

## License

This package is licensed under the MIT License.
