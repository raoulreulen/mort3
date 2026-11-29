/*==============================================================================
 LIFE EXPECTANCY DOCUMENT: results text (portrait, page 1) + landscape tables
 rebuilt from the CSVs in long format (one row per stratum and age) + figures.
 Inputs : $output/table_lel.csv, table_lel_bysex.csv, table_lel_bydecade.csv,
          table_lel_1990plus.csv, table_lyl_bycause.csv, fig_*.png
 Output : $od/manuscript/late death v3 - life expectancy v1.1 <date>.docx
 RCR (Claude-assisted) 29 Nov 2026
==============================================================================*/
do "/Users/raoulreulen/Documents/GitHub/mort3/mort3-00c-rr-setwd-mac.do"

local date : display %tdDDMonCCYY date("`c(current_date)'", "DMY")
local outfile "$od/manuscript/late death v3 - life expectancy v1.1 `date'.docx"

*-------------------------------------------------------------------------------
* helper: nice stratum labels and sort order
*-------------------------------------------------------------------------------
cap program drop nicelab
program define nicelab
	syntax varname
	gen str40 lab = ""
	gen ord = .
	local i = 0
	foreach pair in `"overall|Overall"' `"all survivors|Overall"' `"male|Men"' `"female|Women"' ///
		`"leukaemia|Leukaemia"' `"Hodgkin lymphoma|Hodgkin lymphoma"' `"non-Hodgkin lymphoma|Non-Hodgkin lymphoma"' ///
		`"CNS|CNS tumour"' `"neuroblastoma|Neuroblastoma"' `"heritable retinoblastoma|Heritable retinoblastoma"' ///
		`"non-heritable retinoblastoma|Non-heritable retinoblastoma"' `"Wilms|Wilms tumour"' `"Wilms tumour|Wilms tumour"' ///
		`"bone|Bone sarcoma"' `"soft tissue sarcoma|Soft tissue sarcoma"' `"other|Other"' ///
		`"<1970|Diagnosed before 1970"' `"1970-79|Diagnosed 1970-79"' `"1980-89|Diagnosed 1980-89"' ///
		`"1990-99|Diagnosed 1990-99"' `"2000-06|Diagnosed 2000-06"' {
		local ++i
		gettoken raw nice : pair, parse("|")
		local nice = substr("`nice'", 2, .)
		replace lab = "`nice'" if `varlist'=="`raw'"
		replace ord = `i' if `varlist'=="`raw'"
	}
	assert lab!=""
end

cap program drop addhdr
program define addhdr      // addhdr "h1" "h2" ... : inserts a header observation as row 1 (in variable order)
	gen _o = _n + 1
	local N = _N + 1
	set obs `N'
	replace _o = 1 in `N'
	local rest `"`0'"'
	qui ds
	local allv `r(varlist)'
	foreach v of local allv {
		if "`v'"=="_o" continue
		gettoken h rest : rest
		replace `v' = `"`h'"' in `N'
	}
	sort _o
	drop _o
end

cap program drop ci1
program define ci1   // ci1 newvar est lo hi [fmt]
	args new est lo hi fmt
	if "`fmt'"=="" local fmt "%4.1f"
	gen str30 `new' = string(`est', "`fmt'") + " (" + string(`lo', "`fmt'") + " to " + string(`hi', "`fmt'") + ")"
end

*-------------------------------------------------------------------------------
* TABLE A: all eras, by cancer type (and sex) x age
*-------------------------------------------------------------------------------
import delimited "$output/table_lel.csv", clear varnames(1) stringcols(1 2)
tempfile a
save `a'
import delimited "$output/table_lel_bysex.csv", clear varnames(1) stringcols(1 2)
keep if group=="sex" & inlist(level, "male", "female")
append using `a'
duplicates drop group level a0, force
nicelab level
ci1 str_surv surv_rem_le surv_rem_le_lo surv_rem_le_hi
ci1 str_lel lel lel_lo lel_hi
ci1 str_plost plost plost_lo plost_hi "%3.0f"
gen str_exp  = string(exp_rem_le, "%4.1f") + " (" + string(exp_age_reached, "%3.0f") + ")"
replace str_surv = str_surv + " (" + string(surv_age_reached, "%3.0f") + ")"
gen str_n = string(n_atrisk, "%9.0fc")
gen str_age = string(a0)
sort ord a0
by ord: replace lab = "" if _n>1
keep lab str_age str_n str_exp str_surv str_lel str_plost
order lab str_age str_n str_exp str_surv str_lel str_plost
tempfile tblA
save `tblA'

*-------------------------------------------------------------------------------
* TABLE B: by decade of diagnosis x age
*-------------------------------------------------------------------------------
import delimited "$output/table_lel_bydecade.csv", clear varnames(1) stringcols(1 2)
duplicates drop group level a0, force
nicelab level
ci1 str_surv surv_rem_le surv_rem_le_lo surv_rem_le_hi
ci1 str_lel lel lel_lo lel_hi
ci1 str_plost plost plost_lo plost_hi "%3.0f"
gen str_exp  = string(exp_rem_le, "%4.1f") + " (" + string(exp_age_reached, "%3.0f") + ")"
replace str_surv = str_surv + " (" + string(surv_age_reached, "%3.0f") + ")"
gen str_n = string(n_atrisk, "%9.0fc")
gen str_age = string(a0)
sort ord a0
by ord: replace lab = "" if _n>1
keep lab str_age str_n str_exp str_surv str_lel str_plost
order lab str_age str_n str_exp str_surv str_lel str_plost
tempfile tblB
save `tblB'

*-------------------------------------------------------------------------------
* TABLE C: diagnosed 1990-2006 and 1980-89, by cancer type x age (interaction model)
*-------------------------------------------------------------------------------
import delimited "$output/table_lel_1990plus.csv", clear varnames(1) stringcols(1 2 3 7 21)
duplicates drop era group level a0, force
nicelab level
ci1 str_surv surv_rem_le surv_rem_le_lo surv_rem_le_hi
ci1 str_lel lel lel_lo lel_hi
ci1 str_plost plost plost_lo plost_hi "%3.0f"
gen str_exp  = string(exp_rem_le, "%4.1f") + " (" + string(exp_age_reached, "%3.0f") + ")"
replace str_surv = str_surv + " (" + string(surv_age_reached, "%3.0f") + ")"
gen str_n = string(n_atrisk, "%9.0fc")
gen str_age = string(a0)
gen str_obs = string(max_age_obs, "%3.0f") + " (" + string(pct_le_beyond_obs, "%3.0f") + "%)"
gen eraord = cond(era=="1990-2006", 1, 2)
sort eraord ord a0
gen str_era = era
by eraord ord: replace lab = "" if _n>1
by eraord: replace str_era = "" if _n>1
keep str_era lab str_age str_n str_exp str_surv str_lel str_plost str_obs
order str_era lab str_age str_n str_exp str_surv str_lel str_plost str_obs
tempfile tblC
save `tblC'

*-------------------------------------------------------------------------------
* TABLES D1 / D2: life years lost before age tau (lillies)
*-------------------------------------------------------------------------------
shell grep -v '^#' "$output/table_lyl_bycause.csv" > "$temp/x-mort3-lyl.csv"
import delimited "$temp/x-mort3-lyl.csv", clear varnames(1) bindquote(strict)
keep if (tau==80 & inlist(type, "overall", "sex", "cancer type")) | (tau==60 & type=="decade of diagnosis")
nicelab stratum
gen str_tau = string(tau)
gen str_age = string(age)
gen str_n   = string(n_atrisk, "%9.0fc")
gen flag = cond(extrapolated==1, "*", "")
foreach v in str_le_pop str_lyl_pop {
	cap confirm numeric variable `v'
	if !_rc {
		gen str20 _s = string(`v', "%4.1f")
		drop `v'
		rename _s `v'
	}
}
replace str_le_surv = str_le_surv + flag
sort ord age
by ord: replace lab = "" if _n>1
preserve
	keep lab str_age str_tau str_n str_le_surv str_le_pop str_lyl_surv_total str_lyl_pop str_excess
	order lab str_age str_tau str_n str_le_surv str_le_pop str_lyl_surv_total str_lyl_pop str_excess
	tempfile tblD1
	save `tblD1'
restore
keep lab str_age str_tau str_lyl_surv_total str_recur str_spn str_circ str_resp str_external str_infection str_other
order lab str_age str_tau str_lyl_surv_total str_recur str_spn str_circ str_resp str_external str_infection str_other
tempfile tblD2
save `tblD2'

*-------------------------------------------------------------------------------
* BUILD THE DOCUMENT
*-------------------------------------------------------------------------------
putdocx clear
putdocx begin, font("Arial Narrow", 11) margin(left, 0.8in) margin(right, 0.8in)
putdocx paragraph, style(Title)
putdocx text ("Life expectancy and life years lost among five-year survivors of childhood cancer")
putdocx paragraph
putdocx text ("BCCSS, follow-up to 31 December 2022. Draft results text `date'. Tables and figures follow on later pages."), italic

putdocx paragraph, style(Heading1)
putdocx text ("Results")
putdocx paragraph, style(Heading2)
putdocx text ("Loss in expectation of life")
putdocx paragraph
putdocx text ("A five-year survivor who was alive at age 20 could expect to live to age 74, compared with 81 for a person of the same age and sex in the general population: a loss of 7.6 years (95% CI 7.1 to 7.9), or 12% of the remaining life expected (")
putdocx text ("Table A"), bold
putdocx text ("). The loss narrowed only slowly with age and was still 5.0 years (4.6 to 5.5) for a survivor alive at 50, by which time it amounted to 15% of remaining life. Men and women lost similar numbers of years. The loss varied more than 30-fold by type of childhood cancer, from 0.3 years (0.1 to 1.1) after non-heritable retinoblastoma and 3.3 years after Wilms tumour, through 7.1 years after leukaemia, to 10.4 years after bone sarcoma and 12.5 years (11.7 to 13.1) after a central nervous system tumour (")
putdocx text ("Figure 1"), bold
putdocx text ("). Survivors treated in more recent decades fared better: the loss at age 20 fell from 11.8 years (11.0 to 12.3) for those diagnosed before 1970 to 8.2 years for the 1980s and 4.7 years (4.1 to 5.2) for 2000-06 (")
putdocx text ("Table B, Figure 3"), bold
putdocx text ("). Taking survivors diagnosed from 1990 onwards together, a 20-year-old could expect to reach 76 rather than 81, a loss of 5.4 years (4.9 to 5.9); within this group the loss ranged from 1.5 years (1.0 to 2.3) after Wilms tumour and 4.6 years after leukaemia to 9.1 years after a central nervous system tumour and 13.2 years (10.6 to 16.1) after bone sarcoma (")
putdocx text ("Table C, Figure 2"), bold
putdocx text ("). These era-specific estimates rest on the model's extrapolation beyond the oldest ages so far reached by survivors diagnosed after 1990, about 48 years, and should be read as projections.")

putdocx paragraph, style(Heading2)
putdocx text ("Where the years go")
putdocx paragraph
putdocx text ("Before age 80, survivors alive at 20 lost 12.8 years of life (12.4 to 13.3) against 4.4 years for the general population, an excess of 8.4 years (8.0 to 8.8). Subsequent primary neoplasms accounted for the largest share, 4.4 years (4.2 to 4.7), followed by recurrence or progression of the original cancer, 2.6 years (2.4 to 2.8), and circulatory disease, 2.3 years (2.1 to 2.5); respiratory disease, external causes and infection together accounted for 1.6 years and all other causes for 1.9 (")
putdocx text ("Tables D1 and D2, Figure 4"), bold
putdocx text ("). The balance shifted with age. Years lost to recurrence fell from 2.6 at age 20 to 0.6 at age 50, whereas years lost to subsequent neoplasms (2.9 at 50) and circulatory disease (1.7 at 50) declined much less, so that from age 30 onwards subsequent neoplasms were the largest single source of lost life. Men and women lost the same total, but men lost more years to circulatory disease (2.6 vs 2.0) and external causes (0.9 vs 0.4). By cancer type, survivors of central nervous system tumours lost 18 years before 80, split between recurrence and subsequent neoplasms, and survivors of heritable retinoblastoma lost 18 years, almost all to subsequent neoplasms. Among survivors diagnosed in the 1990s and 2000s the years lost before 60 were less than half those of earlier decades, with recurrence the only component that fell appreciably.")

*---- landscape section for tables
putdocx sectionbreak, landscape margin(left, 0.6in) margin(right, 0.6in) margin(top, 0.7in) margin(bottom, 0.7in)


* ---- Table A
use `tblA', clear
addhdr "Stratum" "Age" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table A. Remaining life expectancy and loss in expectation of life among 5-year survivors of childhood cancer (all eras of diagnosis), compared with the general population of England and Wales, conditional on being alive at age 20, 30, 40 or 50")
putdocx table tA = data(lab str_age str_n str_exp str_surv str_lel str_plost), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tA(1,.), bold border(bottom)
putdocx table tA(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tA(.,1), halign(left)
putdocx table tA(.,2/7), halign(center)
putdocx paragraph
putdocx text ("Flexible parametric relative survival model (attained-age timescale, proportional excess hazards for cancer type, sex and decade of diagnosis). General population: England and Wales 2022 period rates. Survival integrated to age 100. 95% CI from 500 parametric simulations; population rates treated as fixed. Overall, men and women standardised to the cohort mix of cancer type and decade among survivors under follow-up at each age."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table B
use `tblB', clear
addhdr "Stratum" "Age" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table B. Remaining life expectancy and loss in expectation of life by decade of diagnosis, conditional on being alive at age 20, 30, 40 or 50")
putdocx table tB = data(lab str_age str_n str_exp str_surv str_lel str_plost), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tB(1,.), bold border(bottom)
putdocx table tB(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tB(.,1), halign(left)
putdocx table tB(.,2/7), halign(center)
putdocx paragraph
putdocx text ("Same model as Table A. Survivors diagnosed in 1990-99 and 2000-06 had been followed to a maximum age of about 48 and 38 years respectively, so their estimates at ages 40 and 50 are extrapolations of the model and should be read as projections."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table C
use `tblC', clear
addhdr "Era of diagnosis" "Cancer type" "Age" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)" "Oldest age observed (% of survivors' remaining life beyond it)"
putdocx paragraph, style(Heading2)
putdocx text ("Table C. Remaining life expectancy and loss in expectation of life by childhood cancer type for survivors diagnosed 1990-2006 and 1980-89 (model with a cancer type by decade interaction), conditional on being alive at age 20, 30 or 40")
putdocx table tC = data(str_era lab str_age str_n str_exp str_surv str_lel str_plost str_obs), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tC(1,.), bold border(bottom)
putdocx table tC(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tC(.,1/2), halign(left)
putdocx table tC(.,3/9), halign(center)
putdocx paragraph
putdocx text ("Every cell in this table extrapolates beyond the oldest attained age yet observed for that era and cancer type (last column), under the assumption that the excess hazard of each era-type combination keeps the same proportional shape at older ages. The interaction model fitted better than the main-effects model used for Tables A and B (AIC 65,756 vs 65,969)."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table D1
use `tblD1', clear
addhdr "Stratum" "Index age" "Upper age" "Survivors alive at index age (n)" "Survivors: remaining years of life before upper age (95% CI)" "General population: remaining years before upper age" "Survivors: years lost before upper age (95% CI)" "General population: years lost before upper age" "Excess years lost by survivors (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table D1. Life years lost before age 80 (before age 60 for decade of diagnosis) by 5-year survivors of childhood cancer and by the general population, conditional on being alive at the index age")
putdocx table tD1 = data(lab str_age str_tau str_n str_le_surv str_le_pop str_lyl_surv_total str_lyl_pop str_excess), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tD1(1,.), bold border(bottom)
putdocx table tD1(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tD1(.,1), halign(left)
putdocx table tD1(.,2/9), halign(center)
putdocx paragraph
putdocx text ("Non-parametric estimates (lillies, Andersen decomposition) with 500 bootstrap resamples. General population: England and Wales 2022 period rates, weighted by the sex distribution of survivors alive at the index age. * = no survivor in this stratum was followed to the upper age, so the cumulative incidence was carried flat and years lost are understated. Decade of diagnosis uses an upper age of 60 because later decades have not reached 80."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table D2
use `tblD2', clear
addhdr "Stratum" "Index age" "Upper age" "All causes" "Recurrence or progression" "Subsequent primary neoplasm" "Circulatory" "Respiratory" "External" "Infection" "Other causes"
putdocx paragraph, style(Heading2)
putdocx text ("Table D2. Survivors' life years lost before the upper age, decomposed by cause of death (years, 95% CI)")
putdocx table tD2 = data(lab str_age str_tau str_lyl_surv_total str_recur str_spn str_circ str_resp str_external str_infection str_other), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tD2(1,.), bold border(bottom)
putdocx table tD2(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tD2(.,1), halign(left)
putdocx table tD2(.,2/11), halign(center)
putdocx paragraph
putdocx text ("Cause-specific years sum to the all-causes column. Other causes include deaths of unknown cause (n=28) and all remaining ICD chapters. Subtracting the general-population years lost in Table D1 from the all-causes column gives the excess."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Figures
local cap1 "Figure 1. Loss in expectation of life from age 20 by childhood cancer type, all eras of diagnosis"
local cap2 "Figure 2. Loss in expectation of life from age 20 by childhood cancer type, survivors diagnosed 1990-2006 (filled) compared with all eras (hollow)"
local cap3 "Figure 3. Remaining years of life from age 20 for survivors and the general population, by decade of diagnosis"
local cap4 "Figure 4. Life years lost before age 80 from age 20, decomposed by cause of death: overall, by cancer type, and (before age 60) by decade of diagnosis"
local i = 1
foreach f in fig_lel_bydiag fig_lel_bydiag_1990plus fig_le_bydecade fig_lyl_bycause {
	putdocx paragraph, style(Heading2)
	putdocx text ("`cap`i''")
	putdocx paragraph, halign(center)
	putdocx image "$output/`f'.png", width(9.2in)
	if `i'<4 putdocx pagebreak
	local ++i
}
putdocx save "`outfile'", replace
di as result "saved: `outfile'"
exit
