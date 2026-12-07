*Impact of Renaissance Zones on Employment Per 100 People*
xtreg empper renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Renaissance Zones on Log of Real Per Capita Income*
xtreg logrealpci renaissancezonegeneral percent_inrz population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Economic Variables on Property Crimes Per 100 People*
xtreg propcrimeper100 empper realpercapitaincome population medianage percent_black percent_male i.year, fe cluster(county2)

*Impact of Young and Poor Counties on Property Crimes Per 100 People*
xtreg propcrimeper100 empper realpercapitaincome population medianage percent_black percent_male i.year below_medage below_rpci below_medage# below_rpci  , fe cluster(county2)
