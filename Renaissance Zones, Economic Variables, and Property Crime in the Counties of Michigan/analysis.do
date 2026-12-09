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
*Impact of Renaissance Zones on Employment Per 100 People*
xtreg empper renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Renaissance Zones on Log of Real Per Capita Income*
xtreg logrealpci renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Economic Variables on Property Crimes Per 100 People*
xtreg propcrimeper100 empper realpercapitaincome population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Young and Poor Counties on Property Crimes Per 100 People*
xtreg propcrimeper100 empper realpercapitaincome population medianage percent_black percent_male i.year below_medage below_rpci below_medage# below_rpci  , fe cluster(county2)
