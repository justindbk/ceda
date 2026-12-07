## This script fixes errors in the CEDA dataset as downloaded from the yearly 
##    datasets available on the CSU Sacramento/CA SOS website:
##    https://csu-csus.esploro.exlibrisgroup.com/esploro/outputs/dataset/California-Elections-Data-Archive-CEDA/99257830890201671?institution=01CALS_USL

## Authors: Rachel Bernhard and Justin de Benedictis-Kessner
## To add further fixes or to comment on existing fixes, 
##    please contact Justin at jdbk@hks.harvard.edu

## Preamble --------------------------------------------------------------------
library(tidyverse)


## Read data -------------------------------------------------------------------

ceda <- read_rds("ceda_allcandidates_1995-2025.rds")
# merge two raceid vars:
ceda <- ceda %>%
  mutate(race_id = coalesce(race_id,raceid))

# ceda$date <- lubridate::ymd_hms(ceda$date)
# ceda$date <- lubridate::date(ceda$date) # to take out hms from some places
summary(ceda$date) # from 1995 to 2021

## Fixes ----------------------------------------------------------------------
# Kamala Harris's 2003 SF DA race:
# ceda %>% filter(race_id=="200300039") %>% View()
ceda$votes[which(ceda$record_id=="200300151")] <- 105617
ceda$votes[which(ceda$record_id=="200300152")] <- 137111
ceda$elected[which(ceda$record_id=="200300151")] <- "2"
ceda$elected[which(ceda$record_id=="200300152")] <- "1"
ceda$rvotes[which(ceda$record_id=="200300151")] <- 2
ceda$rvotes[which(ceda$record_id=="200300152")] <- 1

# Greg Ficke, Aliso Viejo City Council 2012 (https://www.ocregister.com/2012/12/07/aliso-viejo-says-goodbye-to-garcia-and-ficke/)
ceda$elected[which(ceda$record_id==201201721)] <- 2 # he actually lost

# Marty Graves, Kings River Union School Board 2014 (https://tularecoelections.org/elections/registrar-of-voters/historical-information/prior-election-summary-reports/november-4-2014-general-election/)
ceda$elected[which(ceda$record_id==201405673)] <- 2 # he actually lost

# Clyde Fuller Jr, San Diego Unified 2002 missing district (correct in pdf report)
ceda$area[which(ceda$record_id==200205014)] <- "C" # one cand was previously missing a district

# San Clemente City Council 2012 multiple candidates wrong
# correct results per https://ocvote.gov/data/election-results-archives and https://www.ocregister.com/2012/11/08/san-clemente-council-election-results-stir-joy-worry/
# View(ceda %>% filter(race_id==201200589))
# Robert Baker in results twice -- going to consolidate his entries
# ceda[which(ceda$record_id==201201774),] # this is the one to remove
ceda$votes[which(ceda$record_id==201201775)] <- ceda$votes[which(ceda$record_id==201201775)] + ceda$votes[which(ceda$record_id==201201774)] # adding votes from both his lines
ceda$rvotes[which(ceda$record_id==201201775)] <- 1
# Chris Hamm actually won
ceda$rvotes[which(ceda$record_id==201201885)] <- 2
ceda$elected[which(ceda$record_id==201201885)] <- 1
# other candidates' order
ceda$rvotes[which(ceda$record_id==201201886)] <- 3
ceda$rvotes[which(ceda$record_id==201201887)] <- 4
ceda$rvotes[which(ceda$record_id==201201888)] <- 5
# all cands need vote total and cand number updated:
ceda$totvotes[which(ceda$race_id==201200589)] <- 46998
ceda$cand_number[which(ceda$race_id==201200589)] <- 5
# remove extra entry for Baker
ceda <- ceda %>% filter(is.na(record_id) | record_id!=201201774)

# Don DuBain, Solano County District Attorney 2014 (https://www.thereporter.com/2014/06/11/solano-county-da-race-all-but-settled/)
# View(ceda %>% filter(race_id==20140541))
ceda$elected[which(ceda$record_id==201401156)] <- 2 # incumbent DuBain actually lost to Abrams

# Turlock Joint Elementary in 1995: two separate races for separate districts via CA SOS report
# View(ceda %>% filter(co==50 & year==1995 & place=="Turlock Joint Elementary"))
ceda$area[which(ceda$co==50 & ceda$year==1995 & ceda$place=="Turlock Joint Elementary" & ceda$totvotes==13135)] <- "at-large A" # creating at-large district w/ fake name
ceda$area[which(ceda$co==50 & ceda$year==1995 & ceda$place=="Turlock Joint Elementary" & ceda$totvotes==11602)] <- "at-large B" # creating at-large district w/ fake name

# Las Virgenes Unified was actually a multi-county race across Ventura and LA Counties
# View(ceda %>% filter(place=="Las Virgenes Unified" & year==2013) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Las Virgenes Unified" & ceda$year==1995)] <- 1
ceda$multi_co[which(ceda$place=="Las Virgenes Unified" & ceda$year==2013)] <- 1

# Escondido City Council 2014, 3 losers incorrectly marked winners
# View(ceda %>% filter(race_id==20141041) %>% arrange(votes))
ceda$elected[which(ceda$record_id==201402859)] <- 2 # actually lost
ceda$elected[which(ceda$record_id==201402858)] <- 2 # actually lost
ceda$elected[which(ceda$record_id==201402861)] <- 2 # actually lost

# Solano County Supervisor Dist 4 - 3 losers incorrectly marked winners, totvotes wrong (https://www.thereporter.com/2014/06/04/vasquez-cruises-on-to-victory/)
# View(ceda %>% filter(race_id==20140540))
ceda$elected[which(ceda$record_id==201401152)] <- 2 # actually lost
ceda$elected[which(ceda$record_id==201401153)] <- 2 # actually lost
ceda$elected[which(ceda$record_id==201401154)] <- 2 # actually lost
ceda$totvotes[which(ceda$race_id==20140540)] <- sum(ceda$votes[which(ceda$race_id==20140540)])

# Carpinteria USD 2014 Dist 1 - 1 loser incorrectly marked winner, totvotes wrong
# View(ceda %>% filter(race_id==20141699))
ceda$elected[which(ceda$record_id==201405249)] <- 2 # actually lost
ceda$totvotes[which(ceda$race_id==20141699)] <- 6965 # per http://sbcvote.com/Elect/Resources/Results11_2014/results-1.htm

# Compton USD in 1995 has non-top-vote getting marked winning
# View(ceda %>% filter(place=="Compton Unified" & year==1995) %>% arrange(last))
# Patillo actually won per next election she's incumbent (https://elections.cdn.sos.ca.gov/county-city-school-district-election-results/school_district_report_1999.pdf)
ceda$elected[which(ceda$place=="Compton Unified" & ceda$year==1995 & ceda$last=="Patillo")] <- 1
ceda$elected[which(ceda$place=="Compton Unified" & ceda$year==1995 & ceda$last=="Mays")] <- 2 # lost

# Antelope Valley Community College in 1995 was actually a multi-county race across Kern and LA Counties
# View(ceda %>% filter(place=="Antelope Valley Community College" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Antelope Valley Community College" & ceda$year==1995)] <- 1

# Winters Joint Unified in 1995: actually multi-county in Yolo and Solano Counties
ceda$multi_co[which(ceda$place=="Winters Joint Unified" & ceda$year==1995)] <- 1

# Klamath-Trinity Joint Unified in 1995: actually multi-county in Humboldt and Trinity Counties
ceda$multi_co[which(ceda$place=="Klamath-Trinity Joint Unified" & ceda$year==1995)] <- 1

# Kings River Union Elementary in 2014 has loser cand winning (https://tularecoelections.org/elections/registrar-of-voters/historical-information/prior-election-summary-reports/november-4-2014-general-election/)
# View(ceda %>% filter(race_id==20141816))
ceda$elected[which(ceda$record_id==201405673)] <- 2 # actually lost

# Snowline Joint Unified in 1995 actually multi-county in LA and San Bernardino Counties
# View(ceda %>% filter(place=="Snowline Joint Unified" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Snowline Joint Unified" & ceda$year==1995)] <- 1

# Coalinga-Huron Unified in 1995 actually multi-county in Fresno and Monterey Counties
# View(ceda %>% filter(place=="Coalinga-Huron Unified" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Coalinga-Huron Unified" & ceda$year==1995)] <- 1

# Monson-Sultana Joint Union in 1995 actually multi-county in Fresno and Tulare Counties
# View(ceda %>% filter(place=="Monson-Sultana Joint Union" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Monson-Sultana Joint Union" & ceda$year==1995)] <- 1

# San Bernardino Community College, 1995 actually multi-county between San Bernardino and Riverside Counties
# View(ceda %>% filter(place=="San Bernardino Community College" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="San Bernardino Community College" & ceda$year==1995)] <- 1

# El Camino Community College in 2018 missing district for one candidate
# View(ceda %>% filter(race_id==1644)) # interestingly, this race_id also a diff race in 2020 - race_id not a unique value across years!
ceda$area[which(ceda$record_id==201804679)] <- 2

# Los Angeles City Council Dist 12 in 2011 missing winner (Mitchell Englander had wrong race_id but correct area var)
# View(ceda %>% filter(race_id==20110291)) 
ceda$race_id[which(ceda$record_id==201100305)] <- 20110291

# San Diego Fallbrook CPA in 2018 - different spelling of office for this election across cands in same race
# View(ceda %>% filter(race_id==405 & year==2018)) 
ceda$office[which(ceda$race_id==405 & ceda$co==37 & ceda$year==2018)] <- "MEMBER, Fallbrook CPA"

# Victor Valley Community College in 1995: actually multi-county across LA and San Bernardino Counties
# View(ceda %>% filter(place=="Victor Valley Community College" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Victor Valley Community College" & ceda$year==1995)] <- 1

# San Diego Community College Dist A in 2002 - two cands missing district
# View(ceda %>% filter(race_id==200201593)) 
ceda$area[which(ceda$record_id==200205009)] <- "A"
ceda$area[which(ceda$record_id==200205012)] <- "A"

# Yucaipa-Calimesa Joint Unified in 1995: actually multi-county across Riverside and San Bernardino Counties
# View(ceda %>% filter(place=="Yucaipa-Calimesa Joint Unified" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="Yucaipa-Calimesa Joint Unified" & ceda$year==1995)] <- 1

# King City Joint Union High in 1995: actually multi-county across Monterey and San Benito Counties
# View(ceda %>% filter(place=="King City Joint Union High" & year==1995) %>% arrange(last))
ceda$multi_co[which(ceda$place=="King City Joint Union High" & ceda$year==1995)] <- 1

# EARLIMART ELEMENTARY-R in 1997 - all three candidates got elected (per later 1998 and 2004 results showing they're incumbents), vote_number and elected wrong for two
# View(ceda %>% filter(place=="EARLIMART ELEMENTARY-R" & year==1997) %>% arrange(area,votes))
ceda$elected[which(ceda$record_id==199702332)] <- 1 # actually won
ceda$elected[which(ceda$record_id==199702333)] <- 1 # actually won
ceda$vote_number[which(ceda$record_id==199702332)] <- 1 # one winner
ceda$vote_number[which(ceda$record_id==199702333)] <- 1 # one winner

# INGLEWOOD City Council in 1995: some candidates in April elec missing district, term; and runoff for District 4 not coded as such
# View(ceda %>% filter(place=="INGLEWOOD" & year==1995 & office=="CITY COUNCIL") %>% arrange(area,votes))
ceda$elected[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Hardeman")] <- 3
ceda$elected[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Thomas" & ceda$first=="Ervin \"Tony\"")] <- 3
ceda$area[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Thomas")] <- 4
ceda$area[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Benson")] <- 4
ceda$area[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Stevens")] <- 3
ceda$area[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL" & ceda$last=="Bueno-Flores")] <- 3
ceda$term[which(ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL")] <- "Full"
# regroup constructed 1995 race_ids now that district is known:
inglewood95 <- ceda$place=="INGLEWOOD" & ceda$date=="1995-04-04" & ceda$office=="CITY COUNCIL"
ceda$race_id[which(inglewood95 & ceda$area=="3")] <- ceda$race_id[which(inglewood95 & ceda$last=="Fernandez")]
ceda$race_id[which(inglewood95 & ceda$area=="4")] <- ceda$race_id[which(inglewood95 & ceda$last=="Hardeman")]
rm(inglewood95)

# Lincoln City Treasurer in 1996 - only one candidate, who apparently wasn't elected?
#   no data online - called Placer County elections office on 4/29/22
#   Placer County Elections office (Sarah) said no candidates filed, but there were write-in candidates (Spencer Short)
#   Elections code says that in nonpartisan offices, no candidate will be elected unless they get 50% of vote+1, so no cand won
#   If no one has been nominated, city can just appoint any elector.
# City Clerk's office in Lincoln (Dia) did some digging around.
#   Resolution says that Spencer Short WAS elected per the next meeting minutes
# View(ceda %>% filter(race_id==199600579))
ceda$elected[which(ceda$record_id==199601800)] <- 1

# Plumas County, Director Grizzly Rank CSD, 2016 - all actually got elected per August minutes (https://static1.squarespace.com/static/57fe6fc620099e7176946fb9/t/57ffbcc7b8a79bec49c336f5/1476377800119/Minutes+Board+Meeting+Grizzly+Ranch+August+1++2016.pdf)
# View(ceda %>% filter(place=="Plumas" & office=="DIRECTOR, Grizzly Ranch CSD" & year==2016)) 
ceda$elected[which(ceda$place=="Plumas" & ceda$office=="DIRECTOR, Grizzly Ranch CSD" & ceda$year==2016)] <- 1

# Monterey Superior Court Judge 2008: incorrect candidates listed as going to runoff
# View(ceda2 %>% filter(race_id==200800156))
ceda$elected[which(ceda$record_id==200800404)] <- 3 # actually went to runoff
ceda$elected[which(ceda$record_id==200800401)] <- 3 # actually went to runoff
ceda$elected[which(ceda$record_id==200800402)] <- 2 # actually lost

# AMERICAN CANYON City Council 2006 - runoff incorrectly listed
ceda$elected[which(ceda$record_id==200602092)] <- 2 # actually lost

# BURBANK UNIFIED 2003, Burbank City Council 1999, 2001, 2005, 2013, 2017 all have races that go to a runoff but not for top candidate!

# Humboldt County Supervisor Dist 2 in 2008: no runoff, 2nd and 3rd cands actually lost
ceda$elected[which(ceda$record_id==200800134)] <- 2
ceda$elected[which(ceda$record_id==200800135)] <- 2

## 30 fixes from UC Davis RAs:
# South Lake Tahoe City Council in 2014: vote totals wrong for several candidates (https://edcgov.us/elections/election/099/099.pdf), therefore elected ind wrong for two
ceda$votes[which(ceda$record_id==201401600)] <- 1218
ceda$votes[which(ceda$record_id==201401599)] <- 1383
ceda$votes[which(ceda$record_id==201401601)] <- 1126
ceda$elected[which(ceda$record_id==201401599)] <- 1
ceda$elected[which(ceda$record_id==201401597)] <- 2

# El Dorado County Supervisor dist 4: vote total wrong for Howard Penn (https://edcgov.us/elections/election/099/099.pdf)
ceda$votes[which(ceda$record_id==201400197)] <- 6230

# Alameda County Superior Judge 2016 has winning and losing candidate vote totals/rank switched (https://www.acvote.org/acvote-assets/pdf/elections/2016/11082016/results/november-8-2016-summary-results-report.pdf)
# View(ceda %>% filter(race_id==7 & year==2016))
ceda$votes[which(ceda$record_id==201600011)] <- 256107
ceda$votes[which(ceda$record_id==201600012)] <- 283396
ceda$elected[which(ceda$record_id==201600011)] <- 2
ceda$elected[which(ceda$record_id==201600012)] <- 1


# Merced County Supervisor D1 in 2016: vote total wrong (https://www.yourcentralvalley.com/news/merced-county-election-results-for-supervisor-races/)
ceda$votes[which(ceda$record_id==201600334)] <- 1253

# Fresno County Supervisor D1 in 2014: 2nd cand votes wrong (https://www.co.fresno.ca.us/departments/county-clerk-registrar-of-voters/election-information/election-results/results-of-november-4-2014-statewide-general-election)
ceda$votes[which(ceda$record_id==201400237)] <- 9866

# Parlier Mayor in 2014: 2nd cand votes wrong (https://www.co.fresno.ca.us/departments/county-clerk-registrar-of-voters/election-information/election-results/results-of-november-4-2014-statewide-general-election)
ceda$votes[which(ceda$record_id==201401684)] <- 462

# El Dorado Union High Scholl Board in 2014: 4th cand votes wrong (https://edcgov.us/elections/election/099/099.pdf)
ceda$votes[which(ceda$record_id==201403821)] <- 14927

# Golden Plains Unified in 2014: 2nd place cand vote total wrong (https://www.co.fresno.ca.us/departments/county-clerk-registrar-of-voters/election-information/election-results/results-of-november-4-2014-statewide-general-election)
ceda$votes[which(ceda$record_id==201403871)] <- 272

# Kings Canyon Joint Unified in 2014: winner votes wrong (https://www.co.fresno.ca.us/departments/county-clerk-registrar-of-voters/election-information/election-results/results-of-november-4-2014-statewide-general-election)
ceda$votes[which(ceda$record_id==201403878)] <- 538

# Humboldt County Supervisor in 1998: actually, no error here - SmartVoter has wrong votes b/c Kirk won and was inc in 2002 (https://www.northcoastjournal.com/103102/cover1031.html)
# View(ceda %>% filter(race_id==199800122))

# Humboldt County Supervisor D1 in 2000: vote totals wrong (https://humboldtgov.org/DocumentCenter/View/59722/Final-Canvass-of-Votes---Consolidated-Presidential-Election-November-7-2000?bidId=)
# View(ceda %>% filter(race_id==200000058))
ceda$votes[which(ceda$record_id==200000162)] <- 5085
ceda$votes[which(ceda$record_id==200000163)] <- 6040

# SF County Supervisor D5 in 2000: winner votes wrong (https://sfelections.sfgov.org/november-7-2000-consolidated-presidential-general-election-0)
# View(ceda %>% filter(race_id==200000210))
ceda$votes[which(ceda$record_id==200000587)] <- 12743

# SF County Supervisor D8 in 2000: 2nd cand votes wrong (https://sfelections.sfgov.org/november-7-2000-consolidated-presidential-general-election-0)
# View(ceda %>% filter(race_id==200000213))
ceda$votes[which(ceda$record_id==200000619)] <- 11531

# SF County Supervisor D11 in 2000: winner votes wrong (https://sfelections.sfgov.org/november-7-2000-consolidated-presidential-general-election-0)
# View(ceda %>% filter(race_id==200000216))
ceda$votes[which(ceda$record_id==200000647)] <- 6290

# Round Valley Unified 2001: 2rd cand votes wrong
# View(ceda %>% filter(race_id==200100366))
ceda$votes[which(ceda$record_id==200101653)] <- 167

# Arcata City Council : not sure smartvoter is right (http://www.smartvoter.org/2004/11/02/ca/hm/race/01/)
# View(ceda %>% filter(race_id==200400401))

# Consumnes River CSD in 2005: not sure if SmartVoter correct (http://www.smartvoter.org/2005/11/08/ca/ed/ballot.html)
# View(ceda %>% filter(race_id==200500003))

# McKinleyville CSD in 2005: actually all correct (https://humboldtgov.org/DocumentCenter/View/4006/November-8-2005-Special-Statewide-Consolidated-Election---Final-Canvass-Summary-Report-PDF?bidId=)
# View(ceda %>% filter(race_id==200500009))

# Calexico Unified School Dist in 2006: not clear if SOS results or county results wrong (https://elections.imperialcounty.org/regvoters/ElectionResults/OtherDoctos/AElectionNovember72006.pdf)
# View(ceda %>% filter(race_id==200601286))

# Monterey Superior Judge #2 in 2008: this is actually correct! (https://www.montereycountyelections.us/files/mced/Election_Info/past_results/SOV_2008-11-04.pdf)
# View(ceda %>% filter(race_id==200800157))

# SF County Supervisor D8 in 2010: unclear how to code due to RCV, but winner and just-loser stay same (https://sfelections.org/results/20101102/data/d8.html)
# View(ceda %>% filter(race_id==201000427))
ceda$votes[which(ceda$record_id==201000917)] <- 18239
ceda$votes[which(ceda$record_id==201000915)] <- 14687

# Jurupa Valley City Council in 2012: many votes wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm)
# View(ceda %>% filter(race_id==201200641))
ceda$votes[which(ceda$record_id==201202088)] <- 5644
ceda$votes[which(ceda$record_id==201202089)] <- 5335
ceda$votes[which(ceda$record_id==201202090)] <- 3193
ceda$votes[which(ceda$record_id==201202027)] <- 7083
ceda$votes[which(ceda$record_id==201202028)] <- 5791

# Perris City Council 2012: all votes wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm)
# View(ceda %>% filter(race_id==201200646))
ceda$votes[which(ceda$record_id==201202039)] <- 5642
ceda$votes[which(ceda$record_id==201202106)] <- 3926
ceda$votes[which(ceda$record_id==201202040)] <- 4612
ceda$votes[which(ceda$record_id==201202107)] <- 3659

# Wildomar City Council in 2012: all votes wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm)
# View(ceda %>% filter(race_id==201200649))
ceda$votes[which(ceda$record_id==201202117)] <- 3808
ceda$votes[which(ceda$record_id==201202118)] <- 1334
ceda$votes[which(ceda$record_id==201202046)] <- 4874
ceda$votes[which(ceda$record_id==201202047)] <- 4039

# Coachella City Treasurer in 2012: all votes wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm)
# View(ceda %>% filter(race_id==201200656))
ceda$votes[which(ceda$record_id==201202136)] <- 2780
ceda$votes[which(ceda$record_id==201202142)] <- 2356
ceda$votes[which(ceda$record_id==201202143)] <- 284

# Cathedral City Mayor in 2012: votes all wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm), and winner wrong b/c 13-vote gap (https://kesq.com/news/2012/12/12/cathedral-city-mayor-kathy-derosa-sworn-in/)
# View(ceda %>% filter(race_id==201200663))
ceda$votes[which(ceda$record_id==201202146)] <- 5716
ceda$votes[which(ceda$record_id==201202153)] <- 858
ceda$votes[which(ceda$record_id==201202152)] <- 5729
ceda$elected[which(ceda$record_id==201202152)] <- 1
ceda$elected[which(ceda$record_id==201202146)] <- 2

# Riverside Community College Board D1 in 2012: votes all wrong (https://www.voteinfo.net/eresults/69/Election%20Result.htm)
# View(ceda %>% filter(race_id==201201261))
ceda$votes[which(ceda$record_id==201204156)] <- 22955
ceda$votes[which(ceda$record_id==201204201)] <- 15876

## SF Board of Supervisors: vote_number wrong for all and elected inds wrong for 2nd and 3rd cands in 2008
# View(ceda %>% filter(race_id==200800216) %>% arrange(desc(votes)))
ceda$vote_number[which(ceda$place=="SAN FRANCISCO" & ceda$year==2008 & ceda$office=="COUNTY SUPERVISOR")] <- 1
ceda$elected[which(ceda$record_id==200800552)] <- 2
ceda$elected[which(ceda$record_id==200800554)] <- 2
ceda$elected[which(ceda$record_id==200800587)] <- 2
ceda$elected[which(ceda$record_id==200800585)] <- 2
ceda$elected[which(ceda$record_id==200800555)] <- 2
ceda$elected[which(ceda$record_id==200800561)] <- 2
ceda$elected[which(ceda$record_id==200800565)] <- 2
ceda$elected[which(ceda$record_id==200800566)] <- 2
ceda$elected[which(ceda$record_id==200800569)] <- 2
ceda$elected[which(ceda$record_id==200800567)] <- 2
ceda$elected[which(ceda$record_id==200800571)] <- 2
ceda$elected[which(ceda$record_id==200800572)] <- 2
ceda$elected[which(ceda$record_id==200800577)] <- 2
ceda$elected[which(ceda$record_id==200800575)] <- 2



# Truckee Town Council in 2006: this is correct (https://www.townoftruckee.com/government/town-council/history-of-town-council-members)
# ceda$elected[which(ceda$record_id==200602136)]

# Twin Ridges Elem School District in 2006: this is correct (https://www.gpelections.org/races/deonne-noel-runs-for-school-board-2006/)
# ceda$elected[which(ceda$record_id==200604221)]

# Edgemont CSD in 2001: vote_number wrong for all, elected ind wrong for 2nd and 3rd cands (https://www.voteinfo.net/eresults/04/ElectionResult.htm)
# View(ceda %>% filter(race_id==200100022))
ceda$vote_number[which(ceda$race_id==200100022)] <- 3
ceda$elected[which(ceda$record_id==200100082)] <- 1
ceda$elected[which(ceda$record_id==200100084)] <- 1

## Errors in sheriff elections reported by Emily Farris, June 2022:
# both candidates for 1998 Plumas County Sheriff (race_id==199800346) incorrectly listed as also running in Placer County for sheriff in 1998
# View(ceda %>% filter(race_id==199800331))
# real candidate in another race_id:
# View(ceda %>% filter(race_id==199800330))
# removing two records:
ceda <- ceda %>% filter(record_id != 199800619 | is.na(record_id))
ceda <- ceda %>% filter(record_id != 199800618 | is.na(record_id))

# missing El Dorado 2010 sheriff race?
# actually, this is just listed as "Coroner/Public Administrator/S" rather than "sheriff"
# View(ceda %>% filter(race_id==201000086)) # primary in June
# View(ceda %>% filter(race_id==201000097)) # general in November
# changing office name to be correct:
ceda$office[which(ceda$race_id==201000086)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years
ceda$office[which(ceda$race_id==201000097)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# Kern 2010 sheriff race - same issue:
# View(ceda %>% filter(race_id==201000161)) # primary in June
ceda$office[which(ceda$race_id==201000161)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# Kings County 2010 - same issue:
# View(ceda %>% filter(race_id==201000174)) # primary in June
ceda$office[which(ceda$race_id==201000174)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# Mariposa County 2010
# View(ceda %>% filter(race_id==201000238)) # primary in June
ceda$office[which(ceda$race_id==201000238)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# Nevada County 2010
# View(ceda %>% filter(race_id==201000306)) # primary in June
ceda$office[which(ceda$race_id==201000306)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# Orange County 2010
# View(ceda %>% filter(race_id==201000318)) # primary in June
ceda$office[which(ceda$race_id==201000318)] <- "SHERIFF-CORONER" # consistent w/ past+future years

# Riverside County 2010
# View(ceda %>% filter(race_id==201000358)) # primary in June
ceda$office[which(ceda$race_id==201000358)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# San Bernardino County 2010
# View(ceda %>% filter(race_id==201000391)) # primary in June
ceda$office[which(ceda$race_id==201000391)] <- "SHERIFF-CORONER-PUBLIC ADMINISTRATOR" # consistent w/ future years

# San Joaquin County 2010
# View(ceda %>% filter(race_id==201000431)) # primary in June
ceda$office[which(ceda$race_id==201000431)] <- "SHERIFF-CORONER-PUBLIC ADMINIS" # consistent w/ past years

# Plumas County 2006 - sheriff and other city/county races missing from data
# but these races did happen (primaries in June, general in Nov):
# https://www.plumascounty.us/DocumentCenter/View/16635/06-06-2006-Primary---SOVC?bidId=
# https://www.plumascounty.us/DocumentCenter/View/16642/11-07-2006-General-Final-Report?bidId=
# View(ceda %>% filter(str_detect(tolower(cntyname),"plumas") & year==2006))
plumas06_add <- data.frame(record_id=c(990000001),
                           race_id = c(200699001),
                           co=32, jur=1,cntyname="PLUMAS",
                           year=2006,month=6,date=as.Date("2006-06-06"),
                           place="PLUMAS",
                           office="SHERIFF",recode_office=5,recode_offname="OTHER COUNTY OFFICE",term="Full",
                           last="Bergstrand",first="Terry A.",
                           baldesig="Incumbent", # he won the 2002 election
                           incumb="Y",num_inc=1,cand_number=1,vote_number=1,
                           votes=5272,writein=135,totvotes=5407,percent=0.9750324,
                           elected="1",rvotes=1,checkrunoff=0
)
ceda <- bind_rows(ceda,plumas06_add)

# Mariposa County 2006 - sheriff and other county races missing from data (but has school boards)
# but many of these races happened (June primary and November general):
# https://www.mariposacounty.org/DocumentCenter/View/84809/June-2006-Gubernatorial-Primary-Election
# https://www.mariposacounty.org/DocumentCenter/View/84833/November-2006-Consolidated-General-Election
# View(ceda %>% filter(str_detect(tolower(cntyname),"mariposa") & year==2006))
mariposa06_add <- data.frame(record_id=c(990000002),
                             race_id = c(200699002),
                             co=22, jur=1,cntyname="MARIPOSA",
                             year=2006,month=6,date=as.Date("2006-06-06"),
                             place="MARIPOSA",
                             office="SHERIFF",recode_office=5,recode_offname="OTHER COUNTY OFFICE",term="Full",
                             last="Allen",first="James Jim",
                             baldesig="Appointed Incumbent", # per county mtg minutes http://www.mariposacounty.org/DocumentCenter/View/25133/Resolution_2008-001?bidId=
                             incumb="Y",num_inc=1,cand_number=1,vote_number=1,
                             votes=2661,writein=NA,totvotes=2661,percent=NA,
                             elected="1",rvotes=1,checkrunoff=0
)
ceda <- bind_rows(ceda,mariposa06_add)

# Kern County Sheriff 2018 primary: percent column holds the elected codes (1, 2)
#   instead of vote shares; recompute from votes/totvotes. Candidate last name
#   also misspelled. Reported in GitHub issue #2.
kern18 <- which(ceda$record_id %in% c(201800283, 201800284))
ceda$percent[kern18] <- ceda$votes[kern18] / ceda$totvotes[kern18]
ceda$last[which(ceda$record_id==201800284)] <- "Youngblood" # was "Yougblood"
rm(kern18)

# Heber School Board 1995: percent values garbled (two above 1); candidate votes
#   sum exactly to totvotes, so recompute from votes/totvotes
heber95 <- which(ceda$place=="Heber" & ceda$year==1995 & ceda$office=="School Board")
ceda$percent[heber95] <- ceda$votes[heber95] / ceda$totvotes[heber95]
rm(heber95)

# Other contested races with percent = 1 for candidates who clearly didn't get
#   100% (same pattern as Kern Sheriff 2018 above); votes and totvotes are
#   consistent, so recompute percent from votes/totvotes:
#   Marysville City Council 2014, Carpinteria Unified Area 1 2014,
#   Orange County Sheriff 2018, Contra Costa Supervisor Dist 5 2024 primary
#   (all four candidates' percents garbled; they summed to 2.0)
pct_fix <- which((ceda$year==2014 & ceda$race_id %in% c(20141220, 20141699)) |
                 (ceda$year==2018 & ceda$race_id==312 & ceda$cntyname=="ORANGE") |
                 (ceda$year==2024 & ceda$race_id==35 & ceda$cntyname=="CONTRA COSTA"))
ceda$percent[pct_fix] <- ceda$votes[pct_fix] / ceda$totvotes[pct_fix]
rm(pct_fix)

## Races where totvotes < sum of candidate votes, or more winners than seats --
# Checked against certified results (Dec 2026). In several 2014 races the RA
#   fixes above corrected one candidate to the final count, but CEDA's other
#   figures were from an earlier count, so totals were inconsistent.
# helper: recompute percent for a race after editing votes/totvotes
recompute_pct <- function(df, rows) { df$percent[rows] <- df$votes[rows] / df$totvotes[rows]; df }

# San Francisco Board of Supervisors, Nov 7 2000 (all 11 districts): CEDA has a
#   pre-final count (every district a few hundred votes short, write-ins
#   missing). Corrected to the official Statement of Votes (SF Dept of
#   Elections, saved 12/7/2000:
#   https://web.archive.org/web/20090315064342/http://www.sfgov.org/site/uploadedfiles/elections/ElectionsArchives/2000/november/SOV001107.xls)
ceda$votes[which(ceda$record_id==200000566)] <- 9218 # D1 Yaki
ceda$votes[which(ceda$record_id==200000564)] <- 6831 # D1 McGoldrick
ceda$votes[which(ceda$record_id==200000565)] <- 5347 # D1 Tsai
ceda$votes[which(ceda$record_id==200000563)] <- 2073 # D1 Konopaski
ceda$votes[which(ceda$record_id==200000562)] <- 670 # D1 Jungreis
ceda$votes[which(ceda$record_id==200000567)] <- 26433 # D2 Newsom
ceda$votes[which(ceda$record_id==200000574)] <- 7565 # D3 Peskin
ceda$votes[which(ceda$record_id==200000575)] <- 3111 # D3 Wong
ceda$votes[which(ceda$record_id==200000573)] <- 2669 # D3 Levitan
ceda$votes[which(ceda$record_id==200000569)] <- 2306 # D3 Chung
ceda$votes[which(ceda$record_id==200000571)] <- 2263 # D3 DeNunzio
ceda$votes[which(ceda$record_id==200000568)] <- 2209 # D3 Becerril
ceda$votes[which(ceda$record_id==200000570)] <- 528 # D3 Coleman
ceda$votes[which(ceda$record_id==200000572)] <- 352 # D3 Jacobucci
ceda$votes[which(ceda$record_id==200000582)] <- 10717 # D4 Yee
ceda$votes[which(ceda$record_id==200000580)] <- 4144 # D4 Shanley
ceda$votes[which(ceda$record_id==200000578)] <- 3925 # D4 Hsieh
ceda$votes[which(ceda$record_id==200000576)] <- 3728 # D4 Dudum
ceda$votes[which(ceda$record_id==200000577)] <- 829 # D4 Honda
ceda$votes[which(ceda$record_id==200000581)] <- 661 # D4 Vuong
ceda$votes[which(ceda$record_id==200000579)] <- 548 # D4 Rogers
ceda$votes[which(ceda$record_id==200000591)] <- 8589 # D5 Owens
ceda$votes[which(ceda$record_id==200000589)] <- 3621 # D5 Jaicks
ceda$votes[which(ceda$record_id==200000593)] <- 1273 # D5 Turner
ceda$votes[which(ceda$record_id==200000588)] <- 1210 # D5 Hongisto
ceda$votes[which(ceda$record_id==200000590)] <- 789 # D5 Konopka
ceda$votes[which(ceda$record_id==200000584)] <- 743 # D5 Bagi
ceda$votes[which(ceda$record_id==200000586)] <- 504 # D5 Gaffney
ceda$votes[which(ceda$record_id==200000585)] <- 324 # D5 Barrett
ceda$votes[which(ceda$record_id==200000592)] <- 163 # D5 Palmer
ceda$votes[which(ceda$record_id==200000583)] <- 106 # D5 Anderson
ceda$votes[which(ceda$record_id==200000598)] <- 6023 # D6 Daly
ceda$votes[which(ceda$record_id==200000599)] <- 2931 # D6 Dittenhafer
ceda$votes[which(ceda$record_id==200000609)] <- 2666 # D6 Silver
ceda$votes[which(ceda$record_id==200000605)] <- 2188 # D6 Magilavy
ceda$votes[which(ceda$record_id==200000604)] <- 745 # D6 Jones
ceda$votes[which(ceda$record_id==200000597)] <- 590 # D6 D'Anne
ceda$votes[which(ceda$record_id==200000610)] <- 508 # D6 Wilson
ceda$votes[which(ceda$record_id==200000608)] <- 499 # D6 Saloman
ceda$votes[which(ceda$record_id==200000594)] <- 483 # D6 Blue
ceda$votes[which(ceda$record_id==200000607)] <- 473 # D6 Roughgarden
ceda$votes[which(ceda$record_id==200000606)] <- 407 # D6 Reid
ceda$votes[which(ceda$record_id==200000603)] <- 366 # D6 Jenkins
ceda$votes[which(ceda$record_id==200000601)] <- 210 # D6 Holland
ceda$votes[which(ceda$record_id==200000600)] <- 197 # D6 Dunn
ceda$votes[which(ceda$record_id==200000595)] <- 188 # D6 Brown
ceda$votes[which(ceda$record_id==200000602)] <- 165 # D6 Isner
ceda$votes[which(ceda$record_id==200000596)] <- 51 # D6 Criswell
ceda$votes[which(ceda$record_id==200000615)] <- 13269 # D7 Teng
ceda$votes[which(ceda$record_id==200000611)] <- 6706 # D7 Hall
ceda$votes[which(ceda$record_id==200000614)] <- 3656 # D7 O'Brien
ceda$votes[which(ceda$record_id==200000616)] <- 3270 # D7 Wilson
ceda$votes[which(ceda$record_id==200000612)] <- 2796 # D7 Hoogasian
ceda$votes[which(ceda$record_id==200000613)] <- 472 # D7 Mogannam
ceda$votes[which(ceda$record_id==200000620)] <- 17050 # D8 Leno
ceda$votes[which(ceda$record_id==200000618)] <- 2062 # D8 Green
ceda$votes[which(ceda$record_id==200000622)] <- 1331 # D8 Virginia
ceda$votes[which(ceda$record_id==200000617)] <- 1205 # D8 Bingham
ceda$votes[which(ceda$record_id==200000621)] <- 932 # D8 O'Hearn
ceda$votes[which(ceda$record_id==200000623)] <- 14294 # D9 Ammiano
ceda$votes[which(ceda$record_id==200000625)] <- 2972 # D9 Martinez
ceda$votes[which(ceda$record_id==200000624)] <- 1394 # D9 Bermudez
ceda$votes[which(ceda$record_id==200000626)] <- 1156 # D9 Norlin
ceda$votes[which(ceda$record_id==200000627)] <- 1112 # D9 Tulier
ceda$votes[which(ceda$record_id==200000636)] <- 6477 # D10 Richardson
ceda$votes[which(ceda$record_id==200000635)] <- 4086 # D10 Maxwell
ceda$votes[which(ceda$record_id==200000631)] <- 1767 # D10 Harrison
ceda$votes[which(ceda$record_id==200000632)] <- 1724 # D10 Jackson
ceda$votes[which(ceda$record_id==200000630)] <- 1528 # D10 Chan
ceda$votes[which(ceda$record_id==200000637)] <- 961 # D10 Rodriguez
ceda$votes[which(ceda$record_id==200000638)] <- 791 # D10 Shockey
ceda$votes[which(ceda$record_id==200000639)] <- 784 # D10 Yee
ceda$votes[which(ceda$record_id==200000633)] <- 583 # D10 Jusino
ceda$votes[which(ceda$record_id==200000634)] <- 471 # D10 Manuel
ceda$votes[which(ceda$record_id==200000628)] <- 342 # D10 Banks
ceda$votes[which(ceda$record_id==200000640)] <- 5704 # D11 Brown
ceda$votes[which(ceda$record_id==200000643)] <- 4142 # D11 Lim
ceda$votes[which(ceda$record_id==200000648)] <- 2228 # D11 Silverberg
ceda$votes[which(ceda$record_id==200000641)] <- 915 # D11 Currier
ceda$votes[which(ceda$record_id==200000644)] <- 852 # D11 McConnell
ceda$votes[which(ceda$record_id==200000646)] <- 499 # D11 Petroni
ceda$votes[which(ceda$record_id==200000642)] <- 376 # D11 Huber
ceda$votes[which(ceda$record_id==200000645)] <- 367 # D11 Moran
sf00 <- which(ceda$race_id %in% 200000206:200000216 & ceda$year==2000)
sf00_wi <- c(`1`=72, `2`=637, `3`=63, `4`=65, `5`=60, `6`=48, `7`=60, `8`=67, `9`=44, `10`=54, `11`=36)
ceda$writein[sf00] <- unname(sf00_wi[ceda$area[sf00]])
ceda$totvotes[sf00] <- ave(ceda$votes[sf00], ceda$race_id[sf00], FUN=sum) + ceda$writein[sf00]
ceda <- recompute_pct(ceda, sf00)
# Nine districts went to a Dec 12, 2000 runoff (no majority), but CEDA coded the
#   November leader as elected; in D1 and D7 the leader then lost the runoff.
#   Code the top two as runoff (3) in November and add the runoff results
#   (official SOV: https://web.archive.org/web/20090315064342/http://www.sfgov.org/site/uploadedfiles/elections/ElectionsArchives/2000/december/SOV001212.xls)
sf00_runoff <- data.frame(
  area  = c("1","1","3","3","4","4","5","5","6","6","7","7","8","8","10","10","11","11"),
  last  = c("McGoldrick","Yaki","Peskin","Wong","Yee","Shanley","Gonzalez","Owens","Daly","Dittenhafer",
            "Hall","Teng","Leno","Hansen","Maxwell","Richardson","Sandoval","Brown"),
  votes = c(7486,6887,7202,5212,8453,6329,10384,5503,8472,1998,9333,9294,9578,8866,5887,4762,8345,5363))
nov_idx <- sf00[match(paste(sf00_runoff$area, toupper(sf00_runoff$last)),
                      paste(ceda$area[sf00], toupper(ceda$last[sf00])))]
stopifnot(!anyNA(nov_idx))
ceda$elected[nov_idx] <- "3"
ceda$runoff[nov_idx] <- 1
sf00_dec <- ceda[nov_idx, ] %>%
  mutate(record_id = 990000100 + row_number(),
         race_id = 200099000 + match(area, unique(area)),
         date = as.Date("2000-12-12"), month = 12,
         votes = sf00_runoff$votes, writein = NA, cand_number = 2, vote_number = 1,
         across(any_of(c("raceid","sumvotes","rvotes","runoff","checkrunoff","multi_race_id","multi_cand_id",
                         "multi_co","indivtotal_votes","total_writein","multitotal_votes","newtotvotes",
                         "rindivto","newelected")), ~ NA)) %>%
  group_by(race_id) %>%
  mutate(totvotes = sum(votes), percent = votes / totvotes,
         elected = ifelse(votes == max(votes), "1", "2")) %>%
  ungroup() %>%
  mutate(new_raceid = paste(cntyname, place, office, area, term, date, sep = "_"))
ceda <- bind_rows(ceda, sf00_dec)
rm(sf00, sf00_wi, sf00_runoff, nov_idx, sf00_dec)

# Humboldt County Supervisor D1, 2000: candidate votes correct, but totvotes
#   (8233) came from an earlier count. County final Election Summary Report
#   (12/05/00) total votes 11148
#   (http://web.archive.org/web/20020116213437/http://www.co.humboldt.ca.us:80/election/11-7fin-1.html)
ceda$totvotes[which(ceda$race_id==200000058)] <- 11148
ceda <- recompute_pct(ceda, which(ceda$race_id==200000058))

# San Francisco Supervisor D8, 2010 (ranked-choice): CEDA mixed rounds (Wiener
#   and Mandelman final-round, others and totvotes Round 1). Other SF RCV races
#   in CEDA use Round 1, so use Round 1 here: Wiener 14813, Mandelman 12433
#   (official RCV report, http://web.archive.org/web/20110827022521/http://sfelections.org/results/20101102/data/d8.html)
ceda$votes[which(ceda$record_id==201000917)] <- 14813
ceda$last[which(ceda$record_id==201000917)] <- "Wiener" # was "Weiner"
ceda$votes[which(ceda$record_id==201000915)] <- 12433
ceda <- recompute_pct(ceda, which(ceda$race_id==201000427))

# Victor Valley Community College board, 2005 (3 seats; San Bernardino + LA):
#   San Bernardino rows marked all six candidates elected. Winners Nelson,
#   Henderson, Underhill (SB County results https://uploads.rov.sbcounty.gov/rov/Elections/2005/2005-11-08%20ElectionResults.pdf;
#   oath of office in board minutes 12/13/2005 https://www.vvc.edu/sites/default/files/2024-03/2005-12-13-Minutes-FINAL.pdf)
vvc05 <- which(ceda$race_id %in% c(200500395, 200500515) & ceda$year==2005)
ceda$elected[vvc05] <- ifelse(ceda$last[vvc05] %in% c("Nelson", "Henderson", "Underhill"), "1", "2")
rm(vvc05)

# Calipatria Unified board, 1999 (4 seats): Sadorra, Turner and Westbrook tied
#   at 296 and all five are coded elected. How the tie was broken (lot or
#   runoff, Ed. Code 5016) was NOT FOUND; 2003 results list Sadorra and Turner
#   as incumbents, consistent with Westbrook not being seated, but not proof.
#   Left as is (race_id 199900250).

# El Dorado County Supervisor D4, 2014: Ranalli and total from earlier count.
#   Certified: Ranalli 6961, Penn 6230, total 13237 (El Dorado Official Final
#   Report 11/25/14, https://www.eldoradocounty.ca.gov/files/assets/county/v/1/documents/government/elections/results/2014-11-04-results.pdf)
ceda$votes[which(ceda$record_id==201400196)] <- 6961
ceda$totvotes[which(ceda$race_id==20140103)] <- 13237
ceda <- recompute_pct(ceda, which(ceda$race_id==20140103))

# South Lake Tahoe City Council, 2014 (3 seats): the RA fix above used an earlier
#   report (Lane 1383) and recoded Lane elected/Sass not. Certified final:
#   David 1727, Davis 1461, Sass 1318, Swanson 1289, Laine 1246, Palacio 1218,
#   Grego 1126, total 9414; winners David, Davis, Sass (same El Dorado report)
ceda$votes[which(ceda$record_id==201401595)] <- 1727
ceda$votes[which(ceda$record_id==201401596)] <- 1461
ceda$votes[which(ceda$record_id==201401597)] <- 1318
ceda$votes[which(ceda$record_id==201401598)] <- 1289
ceda$votes[which(ceda$record_id==201401599)] <- 1246
ceda$last[which(ceda$record_id==201401599)] <- "Laine" # official spelling "Brooke Laine"
ceda$elected[which(ceda$record_id==201401597)] <- "1" # Sass won
ceda$elected[which(ceda$record_id==201401599)] <- "2" # Laine lost
ceda$totvotes[which(ceda$race_id==20140710)] <- 9414
ceda <- recompute_pct(ceda, which(ceda$race_id==20140710))

# El Dorado Union High School Board, 2014 (3 seats): certified White 24375,
#   Brown 19291, Cary 18334, Jordan 14927, Divine 9957, total 87280 (same report)
ceda$votes[which(ceda$record_id==201403818)] <- 24375
ceda$votes[which(ceda$record_id==201403819)] <- 19291
ceda$votes[which(ceda$record_id==201403820)] <- 18334
ceda$votes[which(ceda$record_id==201403822)] <- 9957
ceda$totvotes[which(ceda$race_id==20141301)] <- 87280
ceda <- recompute_pct(ceda, which(ceda$race_id==20141301))

# Fresno County Supervisor D1, 2014: certified Pacheco 13482, Xiong 9866,
#   write-in 50, total 23398 (Fresno County Official Final Summary Report,
#   https://fresnocountyca.gov/Departments/County-ClerkRegistrar-of-Voters/Elections/Election-Results/2014/RESULTS-OF-NOVEMBER-4-2014-STATEWIDE-GENERAL-ELECTION)
ceda$votes[which(ceda$record_id==201400236)] <- 13482
ceda$writein[which(ceda$race_id==20140117)] <- 50
ceda$totvotes[which(ceda$race_id==20140117)] <- 23398
ceda <- recompute_pct(ceda, which(ceda$race_id==20140117))

# Parlier Mayor, 2014: certified Beltran 640, Lopez 462, Montano 296,
#   Velasco 82, write-in 3, total 1483 (same Fresno report)
ceda$votes[which(ceda$record_id==201401683)] <- 640
ceda$votes[which(ceda$record_id==201401685)] <- 296
ceda$votes[which(ceda$record_id==201401686)] <- 82
ceda$writein[which(ceda$race_id==20140729)] <- 3
ceda$totvotes[which(ceda$race_id==20140729)] <- 1483
ceda <- recompute_pct(ceda, which(ceda$race_id==20140729))

# Solano County DA, June 2014 primary: totvotes on each row was that candidate's
#   votes + 188 write-ins. Candidate votes match secondary sources (Abrams
#   25085, Du Bain 23574); county certified report could not be retrieved, so
#   total is built from CEDA's own components: 25085 + 23574 + 188 = 48847
ceda$totvotes[which(ceda$race_id==20140541)] <- 48847
ceda <- recompute_pct(ceda, which(ceda$race_id==20140541))

# Santa Maria-Bonita School Board, 2014: "Vote For 2", not 3 (Santa Barbara
#   County certified results, https://sbcvote.com/Elect/Resources/Results11_2014/results-1.htm);
#   winners Lara and Brunello. The multi-county recode below then fixes the
#   SLO County portion's elected codes.
ceda$vote_number[which(ceda$race_id %in% c(20141690, 20141705) & ceda$year==2014)] <- 2

# Las Virgenes Unified School Board, 2013 (3 seats; LA County, Westlake Village,
#   Ventura County). CEDA's LA portion = LA County + Westlake Village's own city
#   election, but for Lawrence only Westlake's vote-by-mail (349) was added
#   instead of all 724. LA County certified (Stein 2549, Cutbill 2212, Ammon
#   1958, Lawrence 1846, Pearl 1481; https://www.lavote.gov/documents/SVC/11052013_SVC.pdf p.45)
#   + Westlake (Stein 687, Cutbill 672, Ammon 372, Lawrence 724, Pearl 687;
#   unofficial, https://lvhf.org/?p=1481) reproduces CEDA's other four figures exactly.
#   District-wide incl. Ventura: Stein 3307, Cutbill 2934, Lawrence 2639,
#   Ammon 2384, Pearl 2200, Kaiser 35 -> winners Stein, Cutbill, Lawrence.
#   LA and Ventura portions aren't linked by multi_race_id, so set elected here.
ceda$votes[which(ceda$record_id==201301302)] <- 1846 + 724
ceda$totvotes[which(ceda$race_id==201300333)] <- 3236 + 2884 + 2330 + 2570 + 2168
ceda <- recompute_pct(ceda, which(ceda$race_id==201300333))
lv13 <- which(ceda$year==2013 & ceda$place=="Las Virgenes Unified")
ceda$elected[lv13] <- ifelse(ceda$last[lv13] %in% c("Stein", "Cutbill", "Lawrence"), "1", "2")
rm(lv13)

# Aliso Viejo City Council, 2012: candidate votes correct; totvotes (26325)
#   omitted Chun's 7256. Official total = 33581 (OC Registrar official
#   cumulative results, https://ocvote.gov/fileadmin/live/gen2012/results.htm)
ceda$totvotes[which(ceda$race_id==201200566)] <- 33581
ceda <- recompute_pct(ceda, which(ceda$race_id==201200566))

# San Clemente City Council, 2012: totvotes correct; Dahl 9565 should be 9555
#   (same OC results page)
ceda$votes[which(ceda$record_id==201201886)] <- 9555
ceda <- recompute_pct(ceda, which(ceda$race_id==201200589))

# Auburn, 2012: CEDA merged two contests. City Clerk: Snyder 2840 (elected),
#   Labrie 2763, write-in 15, total 5618. City Treasurer: Williams 4789
#   (unopposed, elected), write-in 78, total 4867 (Placer County Official
#   Election Summary 11/30/12, https://www.placercountyelections.gov/uploads/documents/11062012/110612_results.pdf)
au12_clerk <- which(ceda$record_id %in% c(201201946, 201201947))
ceda$cand_number[au12_clerk] <- 2
ceda$elected[which(ceda$record_id==201201946)] <- "1" # Snyder won
au12_tr <- which(ceda$record_id==201201944)
ceda$office[au12_tr] <- "City Treasurer"
ceda$race_id[au12_tr] <- 201299001 # new race_id for the separated contest
ceda$cand_number[au12_tr] <- 1
ceda$new_raceid[au12_tr] <- paste(ceda$cntyname[au12_tr], ceda$place[au12_tr], ceda$office[au12_tr],
                                  ceda$area[au12_tr], ceda$term[au12_tr], ceda$date[au12_tr], sep = "_")
rm(au12_clerk, au12_tr)

# Riverside County 2012 races: candidate votes and winners match the official
#   final results, but CEDA's totvotes matches no official figure (not the
#   final total, not ballots cast). Official total = sum of candidate votes
#   (Riverside ROV final results 11/26/12, http://web.archive.org/web/20130115174442/http://www.voteinfo.net/eresults/69/Election%20Result_dtl.htm):
#   Jurupa Valley Council 27046, Perris Council 17839, Wildomar Council 14055,
#   Coachella Treasurer 5420, Cathedral City Mayor 12303, RCCD Area 1 38831
rv12 <- which(ceda$year==2012 & ceda$race_id %in% c(201200641, 201200646, 201200649, 201200656, 201200663, 201201261))
ceda$totvotes[rv12] <- ave(ceda$votes[rv12], ceda$race_id[rv12], FUN = sum)
ceda <- recompute_pct(ceda, rv12)
rm(rv12)

# Seat counts inconsistent with winners established by fixes above:
#   Lincoln City Treasurer 1996 (Short elected per city records; vote_number was 0)
ceda$vote_number[which(ceda$record_id==199601800)] <- 1
#   Grizzly Ranch CSD 2016 (all candidates elected per Aug 2016 minutes): seats =
#   number of candidates in each of the two races
gr16 <- which(ceda$place=="Plumas" & ceda$office=="DIRECTOR, Grizzly Ranch CSD" & ceda$year==2016)
ceda$vote_number[gr16] <- ave(rep(1, length(gr16)), ceda$race_id[gr16], FUN = length)
rm(gr16)

# Monson-Sultana Joint Union Elementary, 2007 (2 seats; Tulare + Fresno): the
#   Fresno portion isn't linked by multi_race_id and coded all three elected.
#   Combined (CEDA Tulare + Fresno): Belknap 91, Veeh 66, Quintana 62 -> Quintana lost
ceda$elected[which(ceda$year==2007 & ceda$race_id==200700279 & ceda$last=="Quintana")] <- "2"

## Multi-county races: district-wide elected codes ----------------------------
# CEDA codes `elected` separately within each county's portion of a race that
#   spans counties, so a small county's rows can mark district-wide losers as
#   elected (e.g., Fall River Joint Unified 2024, Modoc portion). Here, for races
#   linked by multi_race_id across >1 county, sum each candidate's votes across
#   counties, take the top `vote_number` as winners, and apply that result to
#   every county's rows.
# Applied only when the race is cleanly linked and the result agrees with the
#   coding in the county portion with the most votes (so only smaller portions
#   change). Skipped: >1 contest per county linked, inconsistent seats,
#   runoff codes, duplicate last names, differing candidate lists, ties at the
#   cutoff, or disagreement with the largest portion (which can signal a
#   missing county portion); these are left as CEDA coded them.
mc <- ceda %>%
  mutate(rowid = row_number(), ckey = toupper(gsub("[^A-Za-z]", "", last))) %>%
  filter(!is.na(multi_race_id)) %>%
  group_by(year, multi_race_id) %>%
  filter(n_distinct(co) > 1) %>%
  ungroup()
mc_ok <- mc %>%
  group_by(year, multi_race_id) %>%
  summarise(clean = n_distinct(paste(co, race_id)) == n_distinct(co) &
              n_distinct(vote_number) == 1 & !is.na(first(vote_number)) & first(vote_number) > 0 &
              !any(elected == "3") & !any(duplicated(paste(co, ckey))) &
              { s <- split(ckey, co); all(sapply(s, function(v) setequal(v, s[[1]]))) },
            .groups = "drop") %>%
  filter(clean)
mc_cand <- mc %>%
  semi_join(mc_ok, by = c("year", "multi_race_id")) %>%
  group_by(year, multi_race_id, ckey) %>%
  summarise(tv = sum(votes), seats = first(vote_number), .groups = "drop") %>%
  group_by(year, multi_race_id) %>%
  arrange(desc(tv), .by_group = TRUE) %>%
  mutate(tie = if (n() > first(seats)) tv[first(seats)] == tv[first(seats) + 1] else FALSE,
         new_elected = ifelse(row_number() <= first(seats), "1", "2")) %>%
  filter(!any(tie)) %>%
  ungroup()
mc_big <- mc %>%
  group_by(year, multi_race_id, co) %>%
  mutate(cv = sum(votes)) %>%
  group_by(year, multi_race_id) %>%
  filter(co == co[which.max(cv)]) %>%
  ungroup() %>%
  select(year, multi_race_id, ckey, big_elected = elected)
mc_apply <- mc_cand %>%
  left_join(mc_big, by = c("year", "multi_race_id", "ckey")) %>%
  group_by(year, multi_race_id) %>%
  filter(all(new_elected == big_elected)) %>%
  ungroup()
mc_rows <- mc %>%
  inner_join(mc_apply %>% select(year, multi_race_id, ckey, new_elected),
             by = c("year", "multi_race_id", "ckey"))
ceda$elected[mc_rows$rowid] <- mc_rows$new_elected
rm(mc, mc_ok, mc_cand, mc_big, mc_apply, mc_rows)







## Output data ----------------------
# write_csv(ceda,"ceda_allcandidates_1995-2020_fixed.csv")
write_rds(ceda,"ceda_allcandidates_1995-2025_fixed.rds",compress = "gz")
