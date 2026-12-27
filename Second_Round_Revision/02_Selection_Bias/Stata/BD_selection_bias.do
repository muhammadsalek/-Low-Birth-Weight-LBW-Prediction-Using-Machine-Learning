






*=====================================================================
* BANGLADESH SELECTION BIAS ANALYSIS
* Denominator: bw_eligible == 1 (women with recent birth)
* Parallel to Nepal selection bias pipeline
*=====================================================================
cd "E:\f drives\Machine learning based\LBW\Row Data and Codes\Bangladesh"
use "Bangladesh_Descriptive_Clean.dta", clear
svyset [pw=WGT], psu(v021) strata(v022)

* Dynamic eligible N
quietly count if bw_eligible == 1
scalar N_elig = r(N)
display as text "Eligible (recent birth): " as result N_elig

*=====================================================================
* STEP 1 — Survey-weighted characteristics comparison
*=====================================================================
* Continuous
foreach var in mat_age mat_age1st age_first_sex parity hh_size_group {
    svy: mean `var' if bw_eligible == 1, over(bw_included)
}

* Binary
foreach var in mat_working residence hh_head_sex_bin husb_edu ///
    hh_religion health_ins ANC_visit preg_pressure ///
    media internet_use deci_make IPV delivery_mode sex_active pnc {
    svy: tab bw_included `var' if bw_eligible == 1, row se
}

* Categorical
svy: tab bw_included mat_edu if bw_eligible == 1, row se
svy: tab bw_included wealth_cat_req if bw_eligible == 1, row se
svy: tab bw_included hh_division if bw_eligible == 1, row se

*=====================================================================
* STEP 2 — SMD (manual, Stata)
* mat_edu dummies use 0/1/2 (values of mat_edu)
*=====================================================================
capture drop mat_edu_0 mat_edu_1 mat_edu_2
gen mat_edu_0 = (mat_edu == 0) if bw_eligible == 1
gen mat_edu_1 = (mat_edu == 1) if bw_eligible == 1
gen mat_edu_2 = (mat_edu == 2) if bw_eligible == 1

capture drop wealth_1 wealth_2 wealth_3
gen wealth_1 = (wealth_cat_req == 1) if bw_eligible == 1
gen wealth_2 = (wealth_cat_req == 2) if bw_eligible == 1
gen wealth_3 = (wealth_cat_req == 3) if bw_eligible == 1

tempname smd_out
postfile `smd_out' str40 variable str12 type float smd ///
    using "bd_smd_pre.dta", replace

* Continuous
foreach var in mat_age mat_age1st age_first_sex parity hh_size_group {
    quietly svy: mean `var' if bw_eligible==1 & bw_included==1
    scalar m1 = _b[`var']
    quietly svy: mean `var' if bw_eligible==1 & bw_included==0
    scalar m0 = _b[`var']
    quietly sum `var' if bw_eligible==1 & bw_included==1
    scalar sd1 = r(sd)
    quietly sum `var' if bw_eligible==1 & bw_included==0
    scalar sd0 = r(sd)
    scalar smd = (m1 - m0) / sqrt((sd1^2 + sd0^2)/2)
    post `smd_out' ("`var'") ("continuous") (smd)
}

* Binary + dummy-expanded categorical
foreach var in mat_working residence hh_head_sex_bin husb_edu ///
    hh_religion health_ins ANC_visit preg_pressure ///
    media internet_use deci_make IPV delivery_mode sex_active pnc ///
    mat_edu_0 mat_edu_1 mat_edu_2 wealth_1 wealth_2 wealth_3 {
    quietly svy: mean `var' if bw_eligible==1 & bw_included==1
    scalar p1 = _b[`var']
    quietly svy: mean `var' if bw_eligible==1 & bw_included==0
    scalar p0 = _b[`var']
    scalar smd = (p1 - p0) / sqrt((p1*(1-p1) + p0*(1-p0))/2)
    post `smd_out' ("`var'") ("binary") (smd)
}

postclose `smd_out'

*=====================================================================
* STEP 3 — Love plot pre-IPW
*=====================================================================
preserve
use "bd_smd_pre.dta", clear
gen abs_smd = abs(smd)
sort abs_smd
gen ypos = _n

twoway (scatter ypos abs_smd, mlabel(variable) msize(small) ///
    msymbol(circle) mlabsize(vsmall) mlabposition(12)) ///
    , yline(0.1, lpattern(dash) lcolor(red)) ///
    ytitle("Covariate") xtitle("|Standardized Mean Difference|") ///
    xlabel(0(0.1)0.5) ylabel(1/`=_N', nolabels noticks) ///
    title("Love Plot: Included vs Excluded (Bangladesh)") ///
    subtitle("Eligible sample, pre-IPW. Red dashed: |SMD| = 0.1") ///
    legend(off) graphregion(color(white)) ysize(8) xsize(6)
graph export "bd_love_pre_ipw.png", replace width(1600)
restore

*=====================================================================
* STEP 4 — IPW estimation (restricted to bw_eligible == 1)
*=====================================================================
logit bw_included ///
    i.mat_age i.mat_edu i.wealth_cat_req i.residence i.parity ///
    i.ANC_visit i.health_ins i.media i.internet_use i.hh_size_group ///
    i.hh_head_sex_bin ///
    if bw_eligible == 1, vce(cluster v021)

predict p_incl, pr if bw_eligible == 1

* IPW weights (ATE)
capture drop ipw
gen ipw = .
replace ipw = 1/p_incl       if bw_eligible == 1 & bw_included == 1
replace ipw = 1/(1 - p_incl) if bw_eligible == 1 & bw_included == 0

* Combined weight
capture drop WGT_ipw
gen WGT_ipw = WGT * ipw

* Diagnostics
sum ipw if bw_eligible == 1, detail
sum WGT_ipw if bw_eligible == 1, detail

* ESS
capture drop w2
gen w2 = WGT_ipw^2 if bw_eligible == 1
quietly sum WGT_ipw if bw_eligible == 1
scalar sw = r(sum)
quietly sum w2 if bw_eligible == 1
scalar sw2 = r(sum)
scalar ESS = sw^2 / sw2
display as text "ESS = " as result ESS ///
    as text "  N = " as result N_elig ///
    as text "  ESS/N = " as result ESS/N_elig

* Histogram
histogram ipw if bw_eligible == 1, bin(50) ///
    title("IPW weight distribution (Bangladesh, eligible sample)") ///
    xtitle("IPW weight") graphregion(color(white))
graph export "bd_ipw_hist.png", replace width(1200)

*=====================================================================
* STEP 5 — SMD after IPW
*=====================================================================
svyset [pw=WGT_ipw], psu(v021) strata(v022)

tempname smd_post
postfile `smd_post' str40 variable str12 type float smd ///
    using "bd_smd_post.dta", replace

foreach var in mat_age mat_age1st age_first_sex parity hh_size_group {
    quietly svy: mean `var' if bw_eligible==1 & bw_included==1
    scalar m1 = _b[`var']
    quietly svy: mean `var' if bw_eligible==1 & bw_included==0
    scalar m0 = _b[`var']
    quietly sum `var' if bw_eligible==1 & bw_included==1
    scalar sd1 = r(sd)
    quietly sum `var' if bw_eligible==1 & bw_included==0
    scalar sd0 = r(sd)
    scalar smd = (m1 - m0) / sqrt((sd1^2 + sd0^2)/2)
    post `smd_post' ("`var'") ("continuous") (smd)
}

foreach var in mat_working residence hh_head_sex_bin husb_edu ///
    hh_religion health_ins ANC_visit preg_pressure ///
    media internet_use deci_make IPV delivery_mode sex_active pnc ///
    mat_edu_0 mat_edu_1 mat_edu_2 wealth_1 wealth_2 wealth_3 {
    quietly svy: mean `var' if bw_eligible==1 & bw_included==1
    scalar p1 = _b[`var']
    quietly svy: mean `var' if bw_eligible==1 & bw_included==0
    scalar p0 = _b[`var']
    scalar smd = (p1 - p0) / sqrt((p1*(1-p1) + p0*(1-p0))/2)
    post `smd_post' ("`var'") ("binary") (smd)
}

postclose `smd_post'

* Love plot after IPW
preserve
use "bd_smd_post.dta", clear
gen abs_smd = abs(smd)
sort abs_smd
gen ypos = _n

twoway (scatter ypos abs_smd, mlabel(variable) msize(small) ///
    msymbol(circle) mlabsize(vsmall) mlabposition(12)) ///
    , yline(0.1, lpattern(dash) lcolor(red)) ///
    ytitle("Covariate") xtitle("|Standardized Mean Difference|") ///
    xlabel(0(0.1)0.5) ylabel(1/`=_N', nolabels noticks) ///
    title("Love Plot: After IPW (Bangladesh)") ///
    subtitle("Eligible sample, post-IPW. Red dashed: |SMD| = 0.1") ///
    legend(off) graphregion(color(white)) ysize(8) xsize(6)
graph export "bd_love_post_ipw.png", replace width(1600)
restore

*=====================================================================
* STEP 6 — Truncation sensitivity (1%, 5%, 10%)
*=====================================================================
svyset [pw=WGT], psu(v021) strata(v022)

foreach pct in 1 5 10 {
    quietly _pctile ipw if bw_eligible == 1, p(`pct')
    scalar lo = r(r1)
    quietly _pctile ipw if bw_eligible == 1, p(100-`pct')
    scalar hi = r(r1)
    capture drop ipw_t`pct'
    gen ipw_t`pct' = ipw
    replace ipw_t`pct' = lo if ipw_t`pct' < lo
    replace ipw_t`pct' = hi if ipw_t`pct' > hi
    capture drop wgt_t`pct'
    gen wgt_t`pct' = WGT * ipw_t`pct'
    capture drop w2_t`pct'
    gen w2_t`pct' = wgt_t`pct'^2 if bw_eligible == 1
    quietly sum wgt_t`pct' if bw_eligible == 1
    scalar swt = r(sum)
    quietly sum w2_t`pct' if bw_eligible == 1
    scalar sw2t = r(sum)
    scalar ess = swt^2 / sw2t
    display as text "Trunc `pct'%: ESS = " as result ess ///
        as text "  ESS/N = " as result ess/N_elig
    drop w2_t`pct'
}

* Save
save "Bangladesh_Descriptive_Clean_with_IPW.dta", replace














