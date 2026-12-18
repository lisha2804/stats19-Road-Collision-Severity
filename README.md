# stats19-Road-Collision-Severity
R analysis of DfT STATS19 road collision data (2021-2025): severity trends, probability models, hypothesis tests and logistic regression.

## What this project does

It uses the Department for Transport (DfT) STATS19 road safety open data to ask what is linked to how serious a collision is. Eight questions are answered:

1. How are collisions distributed over years, hours and conditions?
2. Do binomial, geometric and normal models fit the data?
3. What is the fatal or serious share, with a 95% confidence interval, and does the central limit theorem hold?
4. Has the fatal or serious share changed between 2021 and 2025?
5. Does the move to injury-based reporting explain the change?
6. Is casualty age related to severity?
7. Is severity related to speed limit and road type?
8. Can severity be predicted from collision conditions?

## Data

The data are not included because the files are large. Download the three "last 5 years" files from the DfT road safety open data page:
https://www.gov.uk/government/statistical-data-sets/road-safety-open-data

- `dft-road-casualty-statistics-collision-last-5-years.csv`
- `dft-road-casualty-statistics-vehicle-last-5-years.csv`
- `dft-road-casualty-statistics-casualty-last-5-years.csv`

ce-recorded data, not causal effects.
- About 8.5% of collisions have missing values that are not random, so each question uses the available cases.
- This repository was made for coursework and is not an official analysis.
