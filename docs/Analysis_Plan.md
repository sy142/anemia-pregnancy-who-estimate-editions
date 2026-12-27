# Analysis plan

Version 1.4, 27 December 2026. Changes after version 1.0 are listed with their dates in the last section and are not deleted.

## Question

How different is a country's four-year change in the prevalence of anemia in pregnancy when the baseline value comes from the 2021 edition of the WHO estimates and the endpoint comes from the 2025 edition, compared with a calculation that takes both values from the 2025 edition?

The first calculation is the result for a reader who takes the baseline from the 2021 edition and the endpoint from the 2025 edition. How often reports are prepared in this way is not examined.

The study compares published values. It does not estimate the prevalence of anemia, it does not show which edition is closer to the prevalence in the population, and it does not show the reasons for a revision.

## Data

| Source | Content | Years |
|---|---|---|
| WHO Global Health Observatory, 2021 edition | Prevalence of anemia in pregnant and non-pregnant women aged 15–49 years, 95% uncertainty intervals | 2000–2019 |
| WHO data platform, 2025 edition | The same indicators and all women aged 15–49 years | 2000–2023 |
| WHO, The global prevalence of anaemia in 2011 (2015), Table A3.3 | Prevalence of anemia in pregnant women, whole percentages | 2011 |
| World Bank, World Development Indicators archive, version of December 2024 | Prevalence of anemia in all women aged 15–49 years, 2021 edition | 2012, 2019 |
| WHO input data for the 2021 edition | Survey records by country, year, level, and pregnancy status | 1993–2020 |
| WHO input data for the 2025 edition | Survey records by country, year, level, pregnancy status, and device | 1993–2024 |
| United Nations, World Population Prospects 2024 | Live births | 2011, 2019 |
| The DHS Program | Percentage of women by number of days of use of iron-containing supplements during the latest pregnancy, by wealth quintile | 2015–2023 |

The study population is the 193 countries with values in both editions. The occupied Palestinian territory, including east Jerusalem, is kept under a separate flag and enters one sensitivity analysis. Nicaragua is present only in the 2021 edition. Countries are grouped by the WHO region given in the downloaded data file of the 2021 edition, and the region is constant over the years. In this file Indonesia belongs to the Western Pacific Region.

All values are published with one decimal. All comparisons are made in tenths of a percentage point, stored as integers.

## Notation

For country i and start year t (2000–2019), O is the value of year t in the 2021 edition, N is the value of year t in the 2025 edition, and L is the value of year t + 4 in the 2025 edition. The revision is R = N − O, the same-edition change is T = L − N, and the mixed-edition change is L − O = R + T.

## Hypotheses

| Name | Statement | Null hypothesis | Role |
|---|---|---|---|
| P1 | Taking the baseline from the earlier edition enlarges the mean absolute four-year change | β = 0 | Primary |
| H1 | In more than half of the countries the absolute revision of the 2019 value is larger than the absolute change from 2019 to 2023 within the 2025 edition | Share of 50% or less | Secondary |
| H2 | The revision changes the 40% class in more countries than time does | Equal numbers | Secondary |
| H3 | The absolute revision is larger in pregnant women than in non-pregnant women | Mean difference = 0 | Secondary |

All tests are two-sided. The Holm adjustment covers H2 and H3. The P values for H1 are not adjusted.

## Primary model (A0)

$$Y_{itv} = |L_{i,t+4} - B_{itv}| = \alpha_{it} + \beta\, I(v = 1) + u_{itv}, \qquad B_{it1} = O_{it},\; B_{it0} = N_{it}$$

The index v is the calculation rule, α is a fixed effect for each pair of country and start year, and β is the mean of the 3860 within-pair differences in percentage points. β answers the question.

Two intervals are always reported together: clusters of 193 countries (t distribution, 192 degrees of freedom) and clusters of six WHO regions (t distribution, 5 degrees of freedom). The P value from all 64 sign patterns of the six regional sums is reported next to them. The standardized difference is the mean within-pair difference divided by the square root of the mean squared difference. The smallest detectable difference (80% power, 5% level) is given for both cluster definitions. The ratio of the two means has a percentile interval from 10,000 country bootstrap samples and a range over samples that leave out one region.

## Analyses and their roles

| Code | Question | Role |
|---|---|---|
| A0 | By how much does mixing editions enlarge the change? | Primary model |
| A1 | Does the difference come from mixing the editions, or from different changes within them? Three calculations in the same 3088 pairs (start years 2000–2015) | Check |
| A2 | How large is the difference in each start year? | Form |
| B1 | How large is it in the transition from 2019 to 2023, and does H1 hold? | Secondary hypothesis |
| B2 | In how many countries does the direction differ? Limits of 0, 0.5, 1, and 2 points | Exploratory count |
| B3 | In how many countries does the 40% class differ (H2), and how certain are the classes? | Secondary hypothesis |
| C1 | Is the pattern the same in the previous change of edition, 2011 to 2015? | Repetition |
| D1 | How much does the change from the 2012 baseline toward the 2030 target differ by edition of the baseline? | Exploratory |
| E1 | In which countries, by survey records and by region, is the revision large? | Exploratory |
| E2 | Is the revision larger than the four-year change also in countries whose survey records are the same in the input lists of the two editions? | Exploratory |
| F1 | What do surveys show about the use of iron-containing supplements by wealth? | Descriptive |
| P | Are the series of the primary model independent between countries and between start years, and what is the interval of β with variances that allow for other forms of dependence? | Check of assumptions |

Rules for single analyses:

- A pair in which |R| > 2|T| always gives a larger absolute mixed-edition change. The number of these pairs and the mean difference in the other pairs are reported. The mean difference is also split into a part that depends only on the sizes of R and T and a part that depends on their directions, because a revision in either direction tends to enlarge an absolute change.
- H1 uses the count of countries, with equal values in the denominator. The share weighted by live births in 2019 is reported next to it. Drawing countries again within regions is a sensitivity analysis.
- In B2, a limit of 0.5 counts changes of more than 0.5 points, and limits of 1 and 2 count changes of at least 1 and 2 points.
- In B3, the approximate probability of a prevalence of 40% or more comes from a two-piece normal distribution on the logit scale. The published value is the median, and the standard deviations on each side come from the published 2.5% and 97.5% limits divided by 1.959964. The probability refers to one edition at a time.
- In C1, the 2015 report gives whole percentages. Every count is therefore reported with its lowest and highest value when each 2011 value varies by up to 0.5 points.
- In D1, the 2021 edition for all women comes from the World Bank archive. A country value must lie between the values for pregnant and non-pregnant women (tolerance 0.1). If this check fails, the analysis uses non-pregnant women.
- E1 uses the input list of the 2025 edition. Countries are grouped by the latest national record for pregnant women, by the latest record for any women, by device, by blood sample, and by WHO region. The revision is described with and without its sign. E1 has no tests, because countries are not independent.
- E2 compares the input lists of the 2021 and 2025 editions. Records are matched by country, begin and end year, administrative level, and pregnancy status. Years that differ by one count as equal if the sample size is equal. Records that remain unmatched and have a record of a nearby year in the other list are read by hand and matched by survey. A match by key is rejected if the references or the sample sizes belong to different surveys or populations. Countries are grouped by their national records: none in either list, the same, added, removed, or both added and removed. National records for women are the main grouping, and national records for pregnant women are the second. Countries with the same records are also counted by whether a record changed from individual-level data in the 2021 edition to summary statistics in the 2025 edition. E2 has no tests.
- In F1, the latest survey that ended in 2015–2023 is used for each country, with at least 50 women in the poorest and richest quintile. No intervals are given, because survey clusters and strata are not published in the tables.
- P uses three series of 193 countries and 20 start years: the absolute mixed-edition change, the absolute same-edition change, and their within-pair difference. The Pesaran CD test has no dependence between countries as its null hypothesis. It is applied to the series without removing year means. The CIPS test (truncated form, with an intercept and with an intercept and trend, 0, 1, and 2 lags) has a unit root in all countries as its null hypothesis. If the CD test does not reject, the Im–Pesaran–Shin test is reported next to it. The Wooldridge test regresses the deviation of the within-pair difference from the country mean on its value in the previous year, and the coefficient is −1/19 without serial correlation. β is also given with variances clustered by country and start year and with Driscoll–Kraay variances (4 lags, because periods that start four years apart share one year, and 6 lags). The intervals clustered by country and by region stay the main intervals, whatever the tests show. A unit root does not change the primary model, because the model does not regress one level series on another.

## Uncertainty

The difference between the calculations is a mean over all 193 countries. It is reported separately from the composition of countries and regions (clustered intervals, bootstrap, sign patterns) and from the uncertainty of the WHO model (published 95% uncertainty intervals). No interval, P value, or simulation is derived for the difference between two editions or two years of the WHO estimates.

## Sensitivity analyses

| Code | Question |
|---|---|
| S1 | Does rounding to one decimal change the count for H1? |
| S2 | Median and signs instead of the mean |
| S3 | β without each WHO region. The region-clustered interval with a small-sample correction (CR2) |
| S4 | Four sets of non-overlapping four-year windows |
| S5 | β and the H1 share weighted by live births in 2019 |
| S6 | H1 with periods of 1, 4, 8, and 12 years up to 2019 |
| S7 | Revision of the change from 2015 to 2019 against the change from 2019 to 2023 |
| S8 | H3 |
| S9 | The occupied Palestinian territory, including east Jerusalem, added |
| S10 | Lowest and highest H1 count over all pairings of revisions and changes between countries |
| S11 | β without the 5% of countries with the largest mean absolute revision |

## Software

R 4.6.1 for all calculations and tables, Python 3.13.16 for figures. The random seed is 20261226.

## Changes

| Date | Change |
|---|---|
| 26 December 2026 | E1 was extended after its results were known. The latest record for any women, the blood sample, the WHO region, and the revision with its sign were added, and the role of E1 was renamed from descriptive to exploratory |
| 26 December 2026 | The table of data sources gives the years of the survey records, and the rules for single analyses were worded more precisely. No calculation was changed |
| 26 December 2026 | After the results were known, the CR2 interval was added to S3, the mean difference was split into two parts, and the shift that is common to all years of a country was also given as a share of the sum of squares of the revisions (S7). The grouping by WHO region was described more precisely. The primary model and its intervals were not changed |
| 27 December 2026 | E2 was included after the results of the other analyses were known. After the results of E2 were known, the countries with the same records were also counted by the form of the data. The primary model, the hypotheses, and the other analyses were not changed |
| 27 December 2026 | P was included after the results of the other analyses were known. Its tests, and the rule that the intervals clustered by country and by region stay the main intervals, were written before the tests were run. The primary model, the hypotheses, and the other analyses were not changed |
