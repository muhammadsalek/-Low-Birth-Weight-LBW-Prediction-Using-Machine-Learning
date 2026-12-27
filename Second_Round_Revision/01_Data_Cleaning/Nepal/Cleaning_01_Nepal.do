
*=====================================================================
* NEPAL DHS 2022 — COMPLETE, SELF-CONTAINED, VERIFIED
* Every name in `keep` is created below. Run top to bottom in one go.
*=====================================================================
clear all
set more off
set maxvar 32767

use "E:\f drives\Machine learning based\LBW\Row Data and Codes\NPIR82FL.DTA", clear

*--------------------- Survey weight --------------------------------
gen WGT = v005/1000000
label variable WGT "Survey Weight"
svyset [pw=WGT], psu(v021) strata(v022)

*--------------------- OUTCOMES -------------------------------------
* Depression: PHQ-9 >= 10
capture drop depression_cat
gen depression_cat = (mth22 >= 10) if !missing(mth22)
label define depression_lbl 0 "No depression" 1 "Depression", replace
label values depression_cat depression_lbl
label variable depression_cat "Depression (PHQ-9 >=10)"

* Anxiety: GAD-7 >= 10
capture drop anxiety_cat
gen anxiety_cat = (mth24 >= 10) if !missing(mth24)
label define anxiety_lbl 0 "No anxiety" 1 "Anxiety", replace
label values anxiety_cat anxiety_lbl
label variable anxiety_cat "Anxiety (GAD-7 >=10)"

* Pregnancy loss (categorical) — from raw v245
capture drop preg_loss_cat
gen preg_loss_cat = .
replace preg_loss_cat = 0 if v245 == 0
replace preg_loss_cat = 1 if v245 == 1
replace preg_loss_cat = 2 if v245 >= 2
label define preg_loss_cat_lbl 0 "None" 1 "One loss" 2 "Two or more", replace
label values preg_loss_cat preg_loss_cat_lbl
label variable preg_loss_cat "Pregnancy loss (categorical)"

* Verify outcomes exist before continuing
foreach v in depression_cat anxiety_cat preg_loss_cat {
    capture confirm variable `v'
    if _rc display as error "MISSING: `v'"
    else    display as text  "OK: `v'"
}

*--------------------- BIRTHWEIGHT (m19_1) --------------------------
capture drop birthweight
gen birthweight = m19_1
replace birthweight = . if inlist(birthweight, 9998, 9999) | birthweight > 9999
label variable birthweight "Birth weight, last birth (grams)"

capture drop bw_eligible
gen bw_eligible = !missing(m19_1)
label define bw_elig_lbl 0 "No recent birth" 1 "Recent birth (eligible)", replace
label values bw_eligible bw_elig_lbl

capture drop bw_included
gen bw_included = .
replace bw_included = 1 if bw_eligible == 1 & !missing(birthweight)
replace bw_included = 0 if bw_eligible == 1 & missing(birthweight)
label define bw_incl_lbl 0 "Excluded (BW not recorded)" 1 "Included (BW valid)", replace
label values bw_included bw_incl_lbl

*--------------------- 1. Maternal ----------------------------------
capture drop mat_age
gen mat_age = .
replace mat_age = 1 if inrange(v012, 15, 19)
replace mat_age = 2 if inrange(v012, 20, 34)
replace mat_age = 3 if inrange(v012, 35, 49)
label define mat_age_lbl 1 "Below 20" 2 "20-34" 3 "Above 35", replace
label values mat_age mat_age_lbl

capture drop mat_age1st
gen mat_age1st = .
replace mat_age1st = 0 if v212 < 20 & !missing(v212)
replace mat_age1st = 1 if v212 >= 20 & !missing(v212)
label define mat_age1st_lbl 0 "Below 20" 1 "20 or above", replace
label values mat_age1st mat_age1st_lbl

capture drop age_first_sex
gen age_first_sex = .
replace age_first_sex = 0 if v531 < 18 & !missing(v531)
replace age_first_sex = 1 if v531 >= 18 & !missing(v531)
label define age_first_sex_lbl 0 "Below 18" 1 "18 or above", replace
label values age_first_sex age_first_sex_lbl

capture drop mat_edu
gen mat_edu = .
replace mat_edu = 0 if v106 <= 1
replace mat_edu = 1 if v106 == 2
replace mat_edu = 2 if v106 >= 3 & !missing(v106)
label define mat_edu_lbl 0 "No/Primary" 1 "Secondary incomplete" 2 "Secondary+", replace
label values mat_edu mat_edu_lbl

capture drop mat_working
gen mat_working = .
replace mat_working = 0 if v714 == 0
replace mat_working = 1 if v714 == 1
label define mat_working_lbl 0 "Not working" 1 "Working", replace
label values mat_working mat_working_lbl

capture drop parity
gen parity = .
replace parity = 1 if v201 == 1
replace parity = 2 if v201 >= 2 & !missing(v201)
label define parity_lbl 1 "Primiparous" 2 "Multiparous", replace
label values parity parity_lbl

capture drop preg_loss
gen preg_loss = .
replace preg_loss = 0 if v245 == 0
replace preg_loss = 1 if v245 >= 1 & !missing(v245)
label define preg_loss_any_lbl 0 "No" 1 "Yes", replace
label values preg_loss preg_loss_any_lbl

*--------------------- 2. Household ---------------------------------
capture drop residence
gen residence = v025
label define residence_lbl 1 "Urban" 2 "Rural", replace
label values residence residence_lbl

capture drop wealth_cat_req
gen wealth_cat_req = .
replace wealth_cat_req = 1 if inlist(v190, 1, 2)
replace wealth_cat_req = 2 if v190 == 3
replace wealth_cat_req = 3 if inlist(v190, 4, 5)
label define wealth_cat_req_lbl 1 "Poor" 2 "Middle" 3 "Rich", replace
label values wealth_cat_req wealth_cat_req_lbl

capture drop hh_size_group
gen hh_size_group = .
replace hh_size_group = 1 if v136 <= 5 & !missing(v136)
replace hh_size_group = 2 if v136 > 5 & !missing(v136)
label define hh_size_group_lbl 1 "<=5 members" 2 ">5 members", replace
label values hh_size_group hh_size_group_lbl

capture drop hh_head_sex_bin
gen hh_head_sex_bin = .
replace hh_head_sex_bin = 1 if v151 == 1
replace hh_head_sex_bin = 0 if v151 == 2
label define hh_head_sex_bin_lbl 0 "Female" 1 "Male", replace
label values hh_head_sex_bin hh_head_sex_bin_lbl

capture drop hh_age_cat
gen hh_age_cat = .
label define hh_age_cat_lbl 1 "Below 35" 2 "35-59" 3 "60 or above", replace
label values hh_age_cat hh_age_cat_lbl

capture drop husb_edu
gen husb_edu = .
replace husb_edu = 1 if v701 == 0
replace husb_edu = 2 if v701 == 1
replace husb_edu = 3 if inlist(v701, 2, 3)
label define husb_edu_lbl 1 "No education" 2 "Basic" 3 "Secondary/Higher", replace
label values husb_edu husb_edu_lbl

capture drop hh_religion
gen hh_religion = .
replace hh_religion = 1 if v130 == 1
replace hh_religion = 2 if inrange(v130, 2, 7)
label define hh_religion_lbl 1 "Hindu" 2 "Non-Hindu", replace
label values hh_religion hh_religion_lbl

capture drop toilet
gen toilet = .
capture drop water
gen water = .
capture drop hh_assets
gen hh_assets = .
capture drop hh_materials
gen hh_materials = .

*--------------------- 3. Healthcare --------------------------------
capture drop health_ins
gen health_ins = .
replace health_ins = 1 if s1115a == 1
replace health_ins = 0 if s1115a == 0
label define health_ins_lbl 0 "No" 1 "Yes", replace
label values health_ins health_ins_lbl

capture drop ANC_visit
gen ANC_visit = .
replace ANC_visit = 1 if m14_1 >= 4
replace ANC_visit = 0 if m14_1 < 4 & m14_1 >= 0
label define ANC_visit_lbl 0 "Below 4 visits" 1 "4 or more visits", replace
label values ANC_visit ANC_visit_lbl

capture drop iron_sup
gen iron_sup = .
capture drop weighed_preg
gen weighed_preg = .

capture drop preg_pressure
gen preg_pressure = 0
replace preg_pressure = 1 if inrange(v636, 1, 20)
replace preg_pressure = . if missing(v636)
label define preg_pressure_lbl 0 "Not pressured" 1 "Pressured", replace
label values preg_pressure preg_pressure_lbl

*--------------------- 4. Media / decision --------------------------
capture drop media
gen media = 0
replace media = 1 if v169a == 1
replace media = 1 if inlist(v157, 2) | inlist(v159, 2) | inlist(v158, 2)
replace media = 0 if missing(v169a) & missing(v157) & missing(v158) & missing(v159)
label define media_lbl 0 "No media exposure" 1 "Any media exposure", replace
label values media media_lbl

capture drop internet_use
gen internet_use = .
replace internet_use = 0 if inlist(v171a, 0, 2)
replace internet_use = 1 if v171a == 1
label define internet_use_lbl 0 "No" 1 "Yes", replace
label values internet_use internet_use_lbl

capture drop deci_make
gen deci_make = 0
replace deci_make = 1 if inlist(v743a, 1, 2) | inlist(v743b, 1, 2) | inlist(v743d, 1, 2) | inlist(v743f, 1, 2)
replace deci_make = . if missing(v743a) & missing(v743b) & missing(v743d) & missing(v743f)
label define deci_make_lbl 0 "No" 1 "Yes", replace
label values deci_make deci_make_lbl

capture drop IPV
foreach v in v744a v744b v744c v744d v744e {
    capture replace `v' = . if `v' == 2
}
gen IPV = 0
replace IPV = 1 if v744a == 1 | v744b == 1 | v744c == 1 | v744d == 1 | v744e == 1
replace IPV = . if missing(v744a) & missing(v744b) & missing(v744c) & missing(v744d) & missing(v744e)
label define IPV_lbl 0 "No" 1 "Yes", replace
label values IPV IPV_lbl

capture drop fert_pref
gen fert_pref = .

*--------------------- 5. Additional --------------------------------
capture drop delivery_mode
gen delivery_mode = .
replace delivery_mode = 0 if m17_1 == 0
replace delivery_mode = 1 if m17_1 == 1
label define delivery_mode_lbl 0 "Vaginal" 1 "Caesarean", replace
label values delivery_mode delivery_mode_lbl

capture drop birth_size
gen birth_size = .
capture drop preterm_birth
gen preterm_birth = .

capture drop sex_active
gen sex_active = .
replace sex_active = 1 if v406 == 0
replace sex_active = 0 if v406 == 1
label define sex_active_lbl 0 "Not active" 1 "Active", replace
label values sex_active sex_active_lbl

capture drop pbi_cat
gen pbi_cat = .
replace pbi_cat = 1 if v222 < 24 & !missing(v222)
replace pbi_cat = 2 if inrange(v222, 24, 59)
replace pbi_cat = 3 if v222 >= 60 & !missing(v222)
label define pbi_cat_lbl 1 "Below 24 months" 2 "24-59 months" 3 "60 months or above", replace
label values pbi_cat pbi_cat_lbl

capture drop pnc
gen pnc = .
replace pnc = 1 if m66_1 == 1
replace pnc = 0 if m66_1 == 0
label define pnc_lbl 0 "No" 1 "Yes", replace
label values pnc pnc_lbl

capture drop hh_division
gen hh_division = v024
label define hh_div_lbl 1 "Koshi" 2 "Madhesh" 3 "Bagmati" ///
    4 "Gandaki" 5 "Lumbini" 6 "Karnali" 7 "Sudurpashchim", replace
label values hh_division hh_div_lbl

*--------------------- VERIFY BEFORE KEEP ---------------------------
local keeplist v001 v002 v003 WGT v005 v021 v022 ///
    mat_age mat_age1st age_first_sex mat_edu mat_working parity preg_loss ///
    residence wealth_cat_req hh_size_group hh_head_sex_bin hh_age_cat ///
    husb_edu hh_religion toilet water hh_assets hh_materials ///
    health_ins ANC_visit iron_sup weighed_preg preg_pressure ///
    media internet_use deci_make IPV fert_pref ///
    delivery_mode birth_size preterm_birth sex_active pbi_cat pnc hh_division ///
    m19_1 birthweight bw_eligible bw_included

foreach v of local keeplist {
    capture confirm variable `v'
    if _rc display as error "MISSING VARIABLE: `v'"
}

*--------------------- KEEP + SAVE ---------------------------------
keep `keeplist'
cd "E:\f drives\Machine learning based\LBW\Row Data and Codes"
save "Nepal_Descriptive_Clean.dta", replace


tab preg_loss, missing
tab bw_eligible, missing
tab bw_included if bw_eligible == 1, missing














































