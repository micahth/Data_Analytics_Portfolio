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

Controls in every model: median age, percent Black, percent male.

**Reproduction check.** Models 1 and 2 match the coefficients and standard errors in the 2017 presentation. The model-1 zone coefficient sits right at the 5% threshold (p = 0.046 here); the original Stata output reported it as not significant, consistent with Stata's small-sample adjustment for clustered errors.

**Correction to the 2017 presentation.** The presentation's property-crime model reported a significant employment effect (−0.031, SE 0.011, p < 0.01). That model omitted year effects and used conventional standard errors. The replication reproduces it exactly (model 3a in `model_results.csv`). With year effects and county clustering, matching models 1 and 2, the employment effect is not significant, consistent with the paper's original conclusion.

## Exploratory staggered event study

![Exploratory event study of employment and income](event_study.svg)

[`event_study.py`](event_study.py) implements the unadjusted group-time comparison and dynamic aggregation of [Callaway and Sant'Anna (2021)](https://doi.org/10.1016/j.jeconom.2020.12.001). For each assumed cohort and year it compares the change since the cohort's year −1 with the change in counties never flagged during 1985–2010. It averages cohort estimates at each event time using the number of treated counties with both observations. The same year −1 reference is used for pre-treatment comparisons; it is normalized to zero, not estimated. The chart covers years −5 through +5 with all 14 treated and 69 comparison counties present in every comparison. No demographic controls are used; these are not the fixed-effects regressions above.

The 1997 cohort has 12 counties; the 1998 and 2001 cohorts have one each. In year +5 the estimates are −0.0106 for the employment ratio (about −1.06 percentage points) and −0.0190 log points for income. A causal interpretation requires parallel untreated trends, no anticipation, and no spillovers into comparison counties. The pre-period estimates are not all zero; they are descriptive and cannot establish parallel trends. **No confidence intervals or significance claims are reported:** the small number of treated counties and singleton cohorts make conventional cluster inference particularly fragile. The results are exploratory, not proof of causal effects.

The chart uses the first positive `renaissancezonegeneral` flag in the archived panel, except that Genesee, Gratiot, Houghton and Ingham are reassigned from 1996 to 1997, the effective year of the original zones according to the [Michigan House analysis](https://www.legislature.mi.gov/documents/1999-2000/billanalysis/House/pdf/1999-HLA-4733-C.pdf) and the paper. **The two later flags should not be treated as verified first-designation dates:** the panel first flags Iosco in 1998 and Macomb in 2001, but the [1999 House analysis](https://www.legislature.mi.gov/documents/1999-2000/billanalysis/House/htm/1999-HLA-4733-C.htm) already lists zones at Wurtsmith in Iosco and the Warren Tank Arsenal in Macomb. [Oscoda Township](https://oscodatownshipmi.gov/community_services/wurtsmith_district.php) says Wurtsmith was granted a zone in 1997; a [1998 Citizens Research Council report](https://crcmich.org/PUBLICAT/1990s/1998/rpt324.pdf) describes the Warren and Wurtsmith zones. These sources identify earlier designations but do not by themselves establish the exact first year of tax eligibility or explain the panel flags. The original staggered timing is therefore doubtful; a contemporaneous designation and effective-date register is needed before treating this as a credible staggered design.

Some flags later revert to zero as zones expire. The analysis retains counties in their assumed first-exposure cohort, so it does not estimate the effect of continuously active incentives. [`event_study_cohorts.csv`](event_study_cohorts.csv) shows both the first flag and assumed cohort.

### Sensitivity, not inference

[`event_study_sensitivity.csv`](event_study_sensitivity.csv) compares the chart's flag-based timing with an **illustrative assumption**, not a verified correction, that both Iosco and Macomb first experienced zones in 1997. Under that assumption all 14 counties are in one cohort and there is no staggered county treatment timing in this sample. At year +5, the employment estimate changes from −0.0106 to −0.0109 and log income from −0.0190 to −0.0095. The file also recomputes the original flag-timing estimate after excluding each treated county entirely, without reclassifying it as a control. At year +5, those leave-one-out estimates range from −0.0153 to −0.0079 for employment and −0.0233 to −0.0135 for log income. Removing a singleton cohort also changes the cohort weights.

These ranges are influence diagnostics, **not confidence intervals**, and cannot establish significance. Small-treated-group methods such as [Conley and Taber (2011)](https://econpapers.repec.org/RePEc:tpr:restat:v:93:y:2011:i:1:p:113-125) require additional assumptions about treated and comparison counties. Zone placement was not randomized, so a permutation test based on arbitrary reassignment would not provide justified causal inference. No method is presented here as resolving the timing and identification problems.

## Design and data limitations

- Zones are smaller than counties. A county-level indicator mixes residents and businesses inside and outside the zone, potentially diluting localized effects. Spillovers or displacement into other counties can also affect the comparison.
- Only 14 counties are ever flagged, with two singleton later cohorts. Selection into zones, the plausibility of parallel trends, and inference with few treated clusters remain major concerns. A staggered estimator alone does not solve them.
- Crime observations cover only about 40 counties in a typical year; the panel is unbalanced and the crime regressions use 1,031 county-years. Reporting and selection may be systematic. The event study uses the more complete employment and income series, not crime.
- The archived panel contains 2,157 usable economic county-years, not a fully balanced 83 × 26 panel. Original zone eligibility, exposure intensity, designation dates, and later expirations need independent verification.

## Data provenance

The analysis uses the archived [`HolmquistData.dta`](HolmquistData.dta), not newly downloaded series. The [2017 paper](Renaissance_Zones_Economic%20Variables_and_Property_Crime_in_the_Counties_of_Michigan.pdf) identifies the following sources and citations; its cited access dates are not necessarily the dates the data were downloaded:

| Variables | Source documented in the paper | Citation/access details and remaining gap |
|---|---|---|
| Zone location and size | Michigan Department of Treasury; MEDC, *Michigan Renaissance Zone Act 376 of 1996, Legislative Report* (2013) | Treasury [Renaissance Zone Information for Individuals](http://www.michigan.gov/documents/3292_4137_7.pdf), cited as accessed 25 April 2017. Exact source rows and county/date coding are not preserved. |
| Income and employment | BEA Regional Data and *Regional Economic Information System, 1969–2008* (2010) | [Regional Data](https://apps.bea.gov/itable/), cited as accessed 8 March 2017. Exact table/series codes, vintage, and income deflator calculations are not preserved; the paper describes income in 2016 dollars. |
| Property crime | FBI Uniform Crime Reports, reported crime by locality | [UCR data tool](https://www.ucrdatatool.gov/Search/Crime/Crime.cfm), cited as accessed 23 March 2017; [property crime definition](https://ucr.fbi.gov/crime-in-the-u.s/2010/crime-in-the-u.s.-2010/property-crime), 29 April 2017. The paper describes voluntary agency reporting; exact extracts and aggregation are not preserved. |
| Population and demographics | U.S. Census Bureau, Michigan general population characteristics for 1980, 1990 and 2000, plus the 2010 Census | [2010 Census data](https://www.census.gov/2010census/data/), cited as accessed 27 April 2017. The full interpolation and source tables are not preserved. |

These are citations recovered from the paper, not a reconstructed download log. Rebuilding the original panel and recording exact tables, pull dates, transformations, and source files remains necessary for full data provenance.

For a future rebuild, the [BEA CAINC1 bulk archive](https://apps.bea.gov/regional/zip/CAINC1.zip) is a candidate for county personal income, population, and nominal income per person; the [BEA regional tables](https://apps.bea.gov/iTable/?ReqID=70) also list CAINC30 economic profiles and employment. BEA employment counts jobs, including self-employment, not necessarily distinct employed residents. These current-vintage sources must be checked against the paper's unspecified historical vintage and 2016-dollar deflator, rather than assumed to reproduce it. The [ICPSR 2010 county UCR documentation](https://www.icpsr.umich.edu/web/NACJD/studies/33523) offers a possible FBI-based rebuild, but describes county imputation and a methodology change beginning in 1994; those data should not be silently substituted for the paper's original locality extracts.

On 11 December 2026, attempts to access the BEA archive and ICPSR documentation from the analysis environment failed at DNS resolution. No raw files were downloaded and no rebuilt series are claimed.

## Files

- [`replicate_models.py`](replicate_models.py): reproduces all models from the Stata dataset (`pip install pandas linearmodels`, then `python replicate_models.py`).
- [`model_results.csv`](model_results.csv): coefficients, standard errors and p-values for every model.
- [`event_study.py`](event_study.py): runs with `python event_study.py` using only the Python standard library. It writes [`event_study_results.csv`](event_study_results.csv), [`event_study_cohorts.csv`](event_study_cohorts.csv), [`event_study_sensitivity.csv`](event_study_sensitivity.csv), and the SVG plot. Run `python -m unittest test_event_study` from this folder for focused checks.
- [`analysis.do`](analysis.do): the same models in Stata, plus extended specifications that add the share of population in a zone and county population. The original `empper` is 100 × `emprat` up to rounding, and `logrealpci` equals `logrpci`; the extended models now use the same names and scales as the Python replication. Income in the extended crime models is now expressed in $10,000s.
- [`HolmquistData.dta`](HolmquistData.dta): analysis dataset. [`final_combined_data.xlsx`](final_combined_data.xlsx), sheet `Sheet3`, is a related Excel version of the county data.
- [Paper](Renaissance_Zones_Economic%20Variables_and_Property_Crime_in_the_Counties_of_Michigan.pdf) and [presentation](holmquist_presentation.pptx) from 2017.
