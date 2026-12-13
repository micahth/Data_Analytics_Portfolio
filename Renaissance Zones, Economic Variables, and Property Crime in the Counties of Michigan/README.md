# Renaissance Zones, Economic Variables, and Property Crime in Michigan Counties

**Context:** Undergraduate economics thesis, 2017. Results reproduced in Python in 2026.

**Question:** Are Michigan Renaissance Zone tax incentives linked to changes in county employment and income, and are employment and income linked to property crime?

**Answer:** No robust link in either case. Zone designation has no significant association with real per-capita income, and only a borderline, slightly negative association with the employment ratio. Neither employment nor income is significantly associated with property crime once year effects and county-clustered standard errors are included. These are associations, not causal estimates.

## Results

County fixed-effects regressions, 83 Michigan counties, 1985–2010, with year indicators and standard errors clustered by county. Produced by [`replicate_models.py`](replicate_models.py); full output, including the controls, is in [`model_results.csv`](model_results.csv).

| Model | Key coefficient | Estimate (SE) | p | Within R² | N |
|---|---|---:|---:|---:|---:|
| 1. Employment ratio | Renaissance Zone | −0.023 (0.012) | 0.05 | 0.56 | 2,157 |
| 2. Log real per-capita income | Renaissance Zone | −0.021 (0.018) | 0.25 | 0.80 | 2,157 |
| 3. Property crime per 100 | Employment ratio | −0.057 (0.053) | 0.28 | 0.50 | 1,031 |
| | Real per-capita income ($10,000s) | 0.002 (0.005) | 0.70 | | |
| 4. Young/low-income counties | Below-median age × below-median income | 0.006 (0.003) | 0.08 | 0.51 | 1,031 |

Controls in every model: median age, percent Black, percent male. Models 1 and 2 match the coefficients and standard errors in the 2017 presentation.

**Correction to the 2017 presentation.** The presentation's property-crime model reported a significant employment effect (−0.031, SE 0.011, p < 0.01). That model omitted year effects and used conventional standard errors. The replication reproduces it exactly (model 3a in `model_results.csv`). With year effects and county clustering, matching models 1 and 2, the employment effect is not significant, consistent with the paper's original conclusion.

## Limitations

- Zones are smaller than counties, so a county-level indicator mixes areas inside and outside the zone and can dilute localized effects.
- Only 14 counties are ever flagged, and zone placement was not random.
- Crime data cover about 40 counties in a typical year; the crime regressions use 1,031 county-years.

An exploratory event study, timing sensitivity checks, fuller limitations and data provenance are in [docs/event_study.md](docs/event_study.md).

## Files

- [`replicate_models.py`](replicate_models.py): reproduces all models (`pip install pandas linearmodels`, then `python replicate_models.py`).
- [`model_results.csv`](model_results.csv): coefficients, standard errors and p-values for every model.
- [`analysis.do`](analysis.do): the same models in Stata, plus extended specifications.
- [`HolmquistData.dta`](HolmquistData.dta): analysis dataset.
- [Paper](Renaissance_Zones_Economic%20Variables_and_Property_Crime_in_the_Counties_of_Michigan.pdf) and [presentation](holmquist_presentation.pptx) from 2017.
