# Resilience loss and gain - summary of the delta analysis

Windows of 5 years (2000-2004 to 2021-2025); deltas between consecutive windows, time stamps 2005-2025.
Data standardised (z-scores per series, seasonal cycle removed, linear detrending in windows with at least 5 points). Signal: Kendall tau of the median |delta| over time (|tau| >= 0.4).

## Mali

- **Absorptive capacity**: resilience loss - tau variance +0.74 (p=0.00), autocorrelation +0.26 (p=0.11), skewness +0.60 (p=0.00). Series present throughout only: variance +0.52, autocorrelation +0.11, skewness +0.58.
- **Adaptive capacity**: mixed / stable - tau variance +0.36 (p=0.02), autocorrelation -0.05 (p=0.79), skewness +0.13 (p=0.42). Series present throughout only: variance +0.26, autocorrelation +0.05, skewness +0.27.
- **Transformative capacity**: mixed / stable - tau variance -0.10 (p=0.57), autocorrelation +0.18 (p=0.27), skewness +0.26 (p=0.11). Series present throughout only: variance +0.04, autocorrelation +0.36, skewness +0.24.

  Categories with loss signals in at least 2 of 3 statistics: Conflict intensity exposure; Nutrition outcomes
  Categories with gain signals in at least 2 of 3 statistics: none

## Mozambique

- **Absorptive capacity**: tendency to loss - tau variance +0.65 (p=0.00), autocorrelation +0.19 (p=0.24), skewness +0.23 (p=0.16). Series present throughout only: variance +0.67, autocorrelation +0.09, skewness +0.00.
- **Adaptive capacity**: tendency to loss - tau variance +0.55 (p=0.00), autocorrelation -0.11 (p=0.49), skewness +0.31 (p=0.05). Series present throughout only: variance +0.44, autocorrelation -0.10, skewness +0.05.
- **Transformative capacity**: mixed / stable - tau variance +0.49 (p=0.00), autocorrelation +0.03 (p=0.88), skewness -0.05 (p=0.79). Series present throughout only: variance +0.28, autocorrelation -0.16, skewness -0.01.

  Categories with loss signals in at least 2 of 3 statistics: Conflict intensity exposure
  Categories with gain signals in at least 2 of 3 statistics: none

## Solomon Islands

- **Absorptive capacity**: tendency to loss - tau variance +0.55 (p=0.00), autocorrelation -0.09 (p=0.61), skewness +0.21 (p=0.20). Series present throughout only: variance +0.39, autocorrelation +0.02, skewness +0.24.
- **Adaptive capacity**: mixed / stable - tau variance +0.13 (p=0.42), autocorrelation -0.10 (p=0.53), skewness -0.02 (p=0.93). Series present throughout only: variance +0.14, autocorrelation -0.14, skewness -0.15.
- **Transformative capacity**: mixed / stable - tau variance +0.16 (p=0.32), autocorrelation +0.23 (p=0.16), skewness -0.16 (p=0.32). Series present throughout only: variance -0.18, autocorrelation +0.18, skewness -0.02.

  Categories with loss signals in at least 2 of 3 statistics: none
  Categories with gain signals in at least 2 of 3 statistics: none

## Caveat
With 26 years of data there are 22 overlapping windows and 21 time stamps of deltas: a Kendall tau must reach about 0.31 (p < 0.05) to be statistically clear. Signals are indicative, not conclusive.
Exceptions: urbanization level (5-year time step) uses windows of two consecutive observations (2000-2005, 2005-2010, ...), so only its variance is analysed and its deltas exist at 2010, 2015, 2020 and 2025; conflict intensity months without records are set to 0 from the start of ACLED coverage (2000 for MLI and MOZ, 2021 for SLB).
Windows overlap by 4 of 5 years, so consecutive deltas are not independent: Kendall p-values are optimistic. The |tau| >= 0.4 rule is kept as the signal criterion.
Robustness: several indicators only start after 2005 (OpenStreetMap 2008, IPC/CH and DTM 2014, floods 2015 ...), which changes which series make up the distributions over time. The 'series present throughout' taus (resilience_signal_by_capacity_balanced_series.csv) use only series with a delta at every time stamp; signals that hold there are not caused by series entering late.


## Indicators without enough observations for a 5-year window
- Mali: Consumption coping (rCSI), Livelihood coping: crisis/emergency, Livelihood coping: stress, Food safety capacity (IHR SPAR), Gini index, National poverty headcount, Poverty headcount ($3.00/day), Poverty headcount ($4.20/day), Exclusive breastfeeding, Iodized salt use, Minimum dietary diversity (children), Minimum meal frequency (children)
- Mozambique: Internally displaced population, Food safety capacity (IHR SPAR), Gini index, National poverty headcount, Poverty headcount ($3.00/day), Poverty headcount ($4.20/day), Exclusive breastfeeding, Iodized salt use, Minimum dietary diversity (children), Minimum meal frequency (children), Child overweight, Stunting, Underweight, Wasting
- Solomon Islands: Food safety capacity (IHR SPAR), Gini index, Poverty headcount ($3.00/day), Poverty headcount ($4.20/day), Child overweight, Stunting, Underweight, Wasting
