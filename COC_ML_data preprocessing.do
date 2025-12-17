
cd "C:\Users\syed.noor\OneDrive\ICDDR,B\BDHS\COC"

use "D:\Toukir PC\Documents\DHS\BDHS 2022\BDBR81DT\BDBR81FL.DTA",clear






************************* ANC ******************



gen wt = v005/1000000
svyset [pw=wt],psu(v001) strata(v022)
drop if  m14==.

******Rename********
rename m2a qualified_doc
rename m2b nurse
rename m2c fwv
rename m2j csba 
rename m2e ma_sacmo 


gen any_anc=0
replace any_anc=1 if inrange(m14,1,20)


gen four_anc=0
replace four_anc=1 if inrange(m14,4,20)
replace four_anc=. if  m14==.
tab four_anc  [iw=wt]

gen any_anc_mtp=0 
replace any_anc_mtp=1 if any_anc==1 & ( qualified_doc==1| nurse==1| fwv==1| csba==1| ma_sacmo==1)
replace any_anc_mtp=. if  m14==.
tab any_anc_mtp  [iw=wt]


gen four_ANC_MTP= four_anc==1 & any_anc_mtp==1
replace four_ANC_MTP =. if m14==.
tab four_ANC_MTP  [iw=wt]

********** Place of delivery ***********

tab m15 [iw=wt]

recode m15 (11=1 "Home") (21/28=2 "Public") (31/36=3 "Private") (41=4 "NGO") (42 96=5 "Others"), gen (del_place_cat)

tab del_place_cat [iw=wt]


recode m15 (10/11=0 "Home")(20/96=1 "Facility"), gen(place_of_delivery)

tab place_of_delivery [iw=wt]


******SBA*********

gen rh_del_pv = 8
	replace rh_del_pv 	= 7 	if m3i == 1 | m3j == 1 | m3k == 1 | m3l == 1 | m3m == 1
	replace rh_del_pv 	= 6 	if m3g == 1
	replace rh_del_pv 	= 4 	if m3d == 1 | m3e == 1   
	replace rh_del_pv 	= 5 	if m3h == 1 | m3f == 1
	replace rh_del_pv 	= 3 	if m3c == 1
	replace rh_del_pv 	= 2 	if m3b == 1
	replace rh_del_pv 	= 1 	if m3a == 1
	replace rh_del_pv 	= 9 	if m3a == 9
	label define pv 			///
	1 "Doctor" 		///
	2 "Nurse/midwife"	///
	3 "Auxiliary midwife" ///
	5 "Community health worker/fieldworker/CHCP" ///
	4 "CSBA/SACMO" ///
	6 "TBA"		///
	7 "Other, not health professional" ///
	8 "No one" ///
	9 "Missing"
	label val rh_del_pv pv
	label var rh_del_pv "Person providing assistance during delivery"
	
//Skilled provider during delivery
	recode rh_del_pv (1/4 = 1 "Skilled provider") (5/9 = 0 "Unskilled provider/ No one") , gen(SBA_delivery)
	label var SBA_delivery "Skilled assistance during delivery"


replace SBA_delivery=.  if  m14==.
tab SBA_delivery [iw=wt]

***************** PNC: Percentage of women with a postnatal check during the first 2 days after birth from a medically trained provider and percentage of births with a postnatal check during the first 2 days  after birth from a medically trained provider*************************



gen pnc_48_mtp_m=0 
replace pnc_48_mtp_m=1 if (m66==1 & inrange(m67,100,202) & inrange(m68,11,15)) | (m62==1 & inrange(m63,100,202) & inrange(m64,11,15))
replace pnc_48_mtp_m=. if  m66==.
tab  pnc_48_mtp_m [iw=wt]



***COC***
gen coc= four_ANC_MTP ==1 & place_of_delivery==1 & SBA_delivery==1 & pnc_48_mtp_m==1
 
tab coc [iw=wt]



ta four_ANC_MTP [iw=wt]
ta four_ANC_MTP place_of_delivery [iw=wt]
ta place_of_delivery SBA_delivery if four_ANC_MTP==1 [iw=wt]

tab SBA_delivery pnc_48_mtp_m if four_ANC_MTP==1 &  place_of_delivery==1 [iw=wt]

************
lab define yesno 0 "No" 1 "Yes"
recode v013 (1/2=1 "15-24") (3=2 "25-29") (4/7=3 "35-49"),gen(wo_age)


recode v730 (15/24=1 "15-24") (25/34=2 "25-34") (35/44=3 "35-44") (96/98=.) (45/max=4 "45+"),gen(hus_age)


clonevar wo_edu = v106

clonevar hus_edu= v701
recode hus_edu (8=.)

recode v716 (. 0 61 = 1 "No") (11/98=2 "Yes") (99998=.), gen (wo_ocu)

recode v704 (. 0 61 = 1 "No") (11/98=2 "Yes") (99998=.), gen (hus_ocu)


recode v130 (1=1) (2/max=2), gen(religion)
lab def reli 1 "Islam" 2 "Others"
lab val religion reli

clonevar wealth_index = v190


gen media = v120==1 | v121==1
lab val media yesno



recode bord (1=1 "1st") (2=2 "2nd") (3/max=3 "3 or more"), gen(birth_order)


recode v367 (2/3=0 "No") (1=1 "Yes"), gen(intended_pregnancy)


clonevar distance_facility = v467d

tab1 v743a v743b v743d v743f
recode v743a v743b v743d v743f (1/3=1)(4/6=0)(7=.),pref(new_) 
tab1 new_v743a new_v743b new_v743d new_v743f [iw=wt]

egen women_autonomy=rowtotal (new_v743a new_v743b new_v743d new_v743f)
tab women_autonomy [iw=wt] 

recode women_autonomy (0=0 "Not-involved")(1/4=1 "Involved"), gen(women_involvement)
tab women_involvement [iw=wt]


recode women_autonomy (0=0 "Low")(1/2=1 "Medium")(3/4=2 "High"), gen(level_women_involvement)
tab level_women_involvement[iw=wt]

recode v245 (0=0 "No") (1/7=1 "Yes"), gen(prev_pl)

clonevar area = v025

clonevar division = v024

saveold "C:\Users\syed.noor\OneDrive\ICDDR,B\BDHS\COC\COC_Data2.dta", version(12)


************************************************************


for var wo_age hus_age wo_edu hus_edu wo_ocu hus_ocu religion wealth_index media birth_order intended_pregnancy level_women_involvement prev_pl distance_facility area division:tabout X using  "Table_Descriptives.xls" [iw=wt] , c(freq col)  mi append f(0 1)


for var wo_age wo_edu wo_ocu religion wealth_index  area division:tabout X internet_access using  "Table_Descriptives_internet.xls" if anc_four_more!=. [iw=wt] , c(freq row)  mi append f(0 1)


tabout  wo_age hus_age wo_edu hus_edu wo_ocu hus_ocu religion wealth_index media birth_order intended_pregnancy level_women_involvement prev_pl distance_facility area division coc using coc_bivariate.xls, ///
c(row ci) f(1 1) clab(Row_% 95%_CI) svy  ///
npos(lab) percent ///
rep
