# Simulate future arm data under PWE model

Wrapper that delegates to simulate_future_arm_pwe() in hybrid_trial.R to
avoid code duplication. Adds guard for n_patients \<= 0.

## Usage

``` r
simulate_future_arm_data(
  n_patients,
  lambda,
  interval_cutpoints,
  accrual_rate,
  followup
)
```

## Arguments

- n_patients:

  Number of patients to simulate

- lambda:

  True hazard rates per interval

- interval_cutpoints:

  Interval boundaries

- accrual_rate:

  Patients per month

- followup:

  Follow-up time in months

## Value

List with events and exposure per interval
