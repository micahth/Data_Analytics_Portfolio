* Renaissance Zones, economic variables and property crime in Michigan counties
* County fixed effects, year indicators, county-clustered standard errors.
* Python replication of the presentation models: replicate_models.py

* --- Models reported in the 2017 presentation ---
* Employment ratio
xtreg emprat renaissancezonegeneral medianage percent_black percent_male i.year, fe cluster(county2)

* Log real per-capita income
xtreg logrpci renaissancezonegeneral medianage percent_black percent_male i.year, fe cluster(county2)

* Property crime per 100 people (real per-capita income in $10,000s)
gen rpci_10k = realpercapitaincome / 10000
xtreg propcrimeper100 rpci_10k emprat medianage percent_black percent_male i.year, fe cluster(county2)

* Young/low-income county interaction
xtreg propcrimeper100 rpci_10k emprat medianage percent_black percent_male below_medage below_rpci belowmedageandrpci i.year, fe cluster(county2)

* --- Extended specifications (add share of population in a zone and population) ---
* The original empper is 100 * emprat; using emprat changes only the units.
*Impact of Renaissance Zones on the employment ratio*
xtreg emprat renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Renaissance Zones on Log of Real Per Capita Income*
* The original logrealpci is identical to logrpci.
xtreg logrpci renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Economic Variables on Property Crimes Per 100 People*
xtreg propcrimeper100 emprat rpci_10k population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Young and Poor Counties on Property Crimes Per 100 People*
xtreg propcrimeper100 emprat rpci_10k population medianage percent_black percent_male below_medage below_rpci belowmedageandrpci i.year, fe cluster(county2)
