# Renaissance Zones, Economic Variables, and Property Crime in Michigan Counties

**Context:** Undergraduate economics thesis, 2017.

**Question:** Are Michigan Renaissance Zone tax incentives linked to changes in county employment and income, and are employment and income linked to property crime?

**Answer:** In the reported fixed-effects models, general Renaissance Zone designation is not statistically significant for employment ratio or log real per-capita income; in the property-crime model, income is not significant, while employment ratio has a negative, statistically significant association with property crime. These are associations, not causal estimates, and the 2017 presentation does not report results for the fourth, young/low-income interaction model.

## Contents

- [Analysis commands](analysis.do) (Stata), [paper](Renaissance_Zones_Economic%20Variables_and_Property_Crime_in_the_Counties_of_Michigan.pdf) (PDF), and [presentation](holmquist_presentation.pptx) (PPTX).
- [`final_combined_data.xlsx`](final_combined_data.xlsx), sheet `Sheet3` (2,170 county-year rows, 34 columns): population, demographics, income, employment, crime, and Renaissance Zone indicators.
- [`HolmquistData.dta`](HolmquistData.dta): Stata dataset.

## Models

The script specifies four county fixed-effects panel regressions with year indicators and county-clustered standard errors:

1. **Employment ratio:** tests whether general Renaissance Zone designation and the share of the county population in a zone are associated with employment per 100 people.
2. **Log real per-capita income:** tests the same zone measures against real per-capita income.
3. **Property crime:** tests whether employment and real per-capita income are associated with property crimes per 100 people.
4. **Younger/low-income counties:** tests whether below-median-age and below-median-real-income indicators, and their interaction, relate to property crime alongside economic and demographic controls.

## Reported results

Coefficients and model statistics are transcribed from the 2017 presentation. The fourth model has no reported coefficient table in the presentation or abstract.

| Model | Reported coefficient | Estimate (standard error) | R² | N |
|---|---|---:|---:|---:|
| Employment ratio | General Renaissance Zone | -0.023 (0.012), not significant | 0.56 | 2,157 |
| Log real per-capita income | General Renaissance Zone | -0.021 (0.018), not significant | 0.80 | 2,157 |
| Property crime per 100 people | Real per-capita income × 10,000 | -0.021 (0.015), not significant | 0.43 | 1,031 |
| Property crime per 100 people | Employment ratio | -0.031** (0.011) | 0.43 | 1,031 |
| Young/low-income interaction | Not reported | — | — | — |

`**` indicates p < 0.01; the presentation defines `*` as p < 0.05 and `***` as p < 0.001. These results do not establish causality.

## Data sources and scope

- **Renaissance Zone designations:** Michigan Department of Treasury and Michigan Economic Development Corporation (MEDC).
- **Per-capita income and employment ratio:** Bureau of Economic Analysis (BEA).
- **Property crime:** FBI Uniform Crime Reports.
- **Population:** U.S. Census Bureau.
- **Coverage:** 83 Michigan counties, 1985–2010; the presentation reports that 14 counties had a Renaissance Zone during this period.

The presentation also mentions the U.S. Chamber of Commerce in its BEA source description; exact underlying series and retrieval dates are not documented. The `.do` file contains model commands, not a complete data preparation or results-export workflow. A modern follow-up could use staggered designation dates for an event-study or difference-in-differences design, while addressing treatment timing and identification assumptions.
