# COVID-19 deaths and census indicators in England

MSc coursework in R: how do age, health and employment in an area relate to its COVID-19 death rate? It combines area-level indicators from the 2011 Census with deaths per thousand people.

## What the script does

1. Checks missing values, outliers and the distribution of the death rate.
2. Compares age and health indicators across areas.
3. Uses Pearson correlations and a KMO test to choose variables.
4. Fits a multiple linear regression on eight indicators.

Code: [`u2550212_DS7006_CW2_RScript.R`](u2550212_DS7006_CW2_RScript.R)

This is area-level data, so it shows associations between places, not causes or individual risk.
