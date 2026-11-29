/*==============================================================================
 LIFE EXPECTANCY DOCUMENT: results text, plain-language summary and methods (portrait) + landscape tables
 rebuilt from the CSVs in long format (one row per stratum and age) + figures.
 Inputs : $output/table_lel.csv, table_lel_bysex.csv, table_lel_bydecade.csv,
          table_lel_1990plus.csv, table_lyl_bycause.csv, fig_*.png
 Output : $od/manuscript/late death v3 - life expectancy v1.3 <date>.docx
 RCR (Claude-assisted) 29 Nov 2026
==============================================================================*/
do "/Users/raoulreulen/Documents/GitHub/mort3/mort3-00c-rr-setwd-mac.do"

local date : display %tdDDMonCCYY date("`c(current_date)'", "DMY")
local outfile "$od/manuscript/late death v3 - life expectancy v1.3 `date'.docx"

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
* TABLE 2: period analysis 2013-2022, overall / sex / cancer type x age
*-------------------------------------------------------------------------------
import delimited "$output/table_lel_period.csv", clear varnames(1) stringcols(1 2)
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
tempfile tblP
save `tblP'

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

putdocx paragraph, style(Heading1)
putdocx text ("Results")
putdocx paragraph, style(Heading2)
putdocx text ("Loss in expectation of life")
putdocx paragraph
putdocx text ("A five-year survivor who was alive at age 20 could expect to live to age 74, compared with 81 for a person of the same age and sex in the general population: a loss of 7.6 years (95% CI 7.1 to 7.9), or 12% of the remaining life expected (")
putdocx text ("Table 1"), bold
putdocx text ("). The loss narrowed only slowly with age and was still 5.0 years (4.6 to 5.5) for a survivor alive at 50, by which time it amounted to 15% of remaining life. Men and women lost similar numbers of years. The loss varied more than 30-fold by type of childhood cancer, from 0.3 years (0.1 to 1.1) after non-heritable retinoblastoma and 3.3 years after Wilms tumour, through 7.1 years after leukaemia, to 10.4 years after bone sarcoma and 12.5 years (11.7 to 13.1) after a central nervous system tumour (")
putdocx text ("Figure 1"), bold
putdocx text ("). Survivors treated in more recent decades fared better: the loss at age 20 fell from 11.8 years (11.0 to 12.3) for those diagnosed before 1970 to 8.2 years for the 1980s and 4.7 years (4.1 to 5.2) for 2000-06 (")
putdocx text ("Table 3, Figure 3"), bold
putdocx text ("). Taking survivors diagnosed from 1990 onwards together, a 20-year-old could expect to reach 76 rather than 81, a loss of 5.4 years (4.9 to 5.9); within this group the loss ranged from 1.5 years (1.0 to 2.3) after Wilms tumour and 4.6 years after leukaemia to 9.1 years after a central nervous system tumour and 13.2 years (10.6 to 16.1) after bone sarcoma (")
putdocx text ("Table 4, Figure 2"), bold
putdocx text ("). These era-specific estimates rest on the model's extrapolation beyond the oldest ages so far reached by survivors diagnosed after 1990, about 48 years, and should be read as projections. A period analysis restricted to follow-up in 2013 to 2022, which uses the excess mortality observed at each age in that window and so needs no extrapolation across decades, gave a larger loss: 9.2 years (7.9 to 9.9) at age 20, 8.4 years at 30, 7.0 years at 40 and 5.6 years (5.0 to 6.4) at 50, with a survivor alive at 20 reaching 72 rather than 81 (")
putdocx text ("Table 2"), bold
putdocx text ("). The period and decade-specific estimates differ because they make opposite assumptions about the future: the period estimate assumes that survivors who are young today will face, at older ages, the excess mortality now seen in survivors treated in the 1960s to 1980s, whereas the decade-specific model assumes that the lower excess mortality of recent decades persists at all ages.")

putdocx paragraph, style(Heading2)
putdocx text ("Where the years go")
putdocx paragraph
putdocx text ("Before age 80, survivors alive at 20 lost 12.8 years of life (12.4 to 13.3) against 4.4 years for the general population, an excess of 8.4 years (8.0 to 8.8). Subsequent primary neoplasms accounted for the largest share, 4.4 years (4.2 to 4.7), followed by recurrence or progression of the original cancer, 2.6 years (2.4 to 2.8), and circulatory disease, 2.3 years (2.1 to 2.5); respiratory disease, external causes and infection together accounted for 1.6 years and all other causes for 1.9 (")
putdocx text ("Tables 5 and 6, Figure 4"), bold
putdocx text ("). The balance shifted with age. Years lost to recurrence fell from 2.6 at age 20 to 0.6 at age 50, whereas years lost to subsequent neoplasms (2.9 at 50) and circulatory disease (1.7 at 50) declined much less, so that from age 30 onwards subsequent neoplasms were the largest single source of lost life. Men and women lost the same total, but men lost more years to circulatory disease (2.6 vs 2.0) and external causes (0.9 vs 0.4). By cancer type, survivors of central nervous system tumours lost 18 years before 80, split between recurrence and subsequent neoplasms, and survivors of heritable retinoblastoma lost 18 years, almost all to subsequent neoplasms. Among survivors diagnosed in the 1990s and 2000s the years lost before 60 were less than half those of earlier decades, with recurrence the only component that fell appreciably.")

*---- methods (user edits of v1.2 carried over; comments addressed)
putdocx paragraph, style(Heading1)
putdocx text ("Methods")
putdocx paragraph, style(Heading2)
putdocx text ("General population death rates")
putdocx paragraph
putdocx text ("All-cause death rates for England and Wales by sex, five-year age band and calendar year from 1950 to 2024 [source to confirm: Office for National Statistics] supplied the expected mortality for the survival models. The comparison life expectancy for the general population was calculated from the death rates observed in 2022, applied at every single year of age up to 100 for the same sex (a period life table), so that survivors and the general population are compared under the same, current mortality conditions.")
putdocx paragraph, style(Heading2)
putdocx text ("Loss in expectation of life")
putdocx paragraph
putdocx text ("We fitted a flexible parametric relative survival model (Royston-Parmar) with attained age as the timescale and the England and Wales death rate for each survivor's sex, age and calendar year as the expected hazard. Survivors entered the analysis at their age at five-year survival, which ranged from 5 to 20 years, and remained at risk until death or 31 December 2022. Because the timescale is age rather than time since diagnosis, entry at different ages is handled as left truncation (delayed entry) at the age of five-year survival. The log cumulative excess hazard was modelled as a restricted cubic spline of log attained age with five degrees of freedom, that is four internal knots placed at centiles of the ages at death, enough to follow an excess hazard that falls steeply between ages 5 and 30 and then flattens. Cancer type, sex and decade of diagnosis entered as covariates whose effects were assumed proportional on the excess hazard scale. To estimate life expectancy by cancer type within an era of diagnosis we fitted a second model that added an interaction between cancer type and decade of diagnosis; it fitted better than the main-effects model (AIC 65,756 versus 65,969).")
putdocx paragraph
putdocx text ("For each combination of cancer type, sex and decade of diagnosis the model gives the survivors' all-cause survival curve as the product of the general population survival curve and the modelled relative survival. Remaining life expectancy from an index age (20, 30, 40 or 50 years) is the area under this curve from the index age to age 100, by which age the general population curve has effectively reached zero. The corresponding value for the general population is the area under the population survival curve alone. The loss in expectation of life is the general population remaining life expectancy minus the survivors' remaining life expectancy, in years, and the proportion of remaining life lost is this loss divided by the general population remaining life expectancy. Remaining life expectancy for all survivors combined, for each sex and for each cancer type was obtained by averaging the type by sex by decade specific survival curves, weighted by the distribution of those characteristics among survivors under follow-up at the index age. Confidence intervals were obtained by drawing 500 sets of model coefficients from their estimated multivariate normal distribution and repeating the calculation for each set; the general population rates were treated as known. Survivors diagnosed after 1990 have not yet been followed beyond their late forties, so for these groups the model predicts the excess hazard at older ages from the age pattern seen in earlier decades, under the proportional hazards assumption. For each such estimate we report the oldest age reached by survivors in the group and the proportion of the expected remaining life that lies beyond that age.")
putdocx paragraph, style(Heading2)
putdocx text ("Period estimate of loss in expectation of life")
putdocx paragraph
putdocx text ("The estimates above average over survivors treated between 1940 and 2006. To obtain an estimate that reflects the excess mortality currently experienced at every age, we also fitted the model using only follow-up between 1 January 2013 and 31 December 2022 (a period analysis, as introduced for cancer survival by Brenner). Each survivor contributed the ages they passed through within this window, entering at the later of five-year survival and 1 January 2013, so that the excess hazard at each age is estimated from survivors who were that age during 2013 to 2022. Decade of diagnosis was omitted from this model because, within a ten-year window, it is determined by attained age. Remaining life expectancy was then calculated as above, standardised to the cancer type and sex distribution of survivors under follow-up at each index age. This estimate assumes that a survivor aged 20 today will experience, as they grow older, the excess mortality now observed in older survivors, who were treated in earlier decades.")
putdocx paragraph, style(Heading2)
putdocx text ("Life years lost by cause")
putdocx paragraph
putdocx text ("To attribute the lost years to specific causes of death we used the method of Andersen, which splits the total years of life lost before a chosen upper age into the years lost to each cause of death (implemented in the R package lillies). For survivors alive at the index age, the life years lost before an upper age (80 years; 60 years for decade of diagnosis, because later decades have not reached 80) equal the upper age minus the index age minus the area under the Kaplan-Meier survival curve, allowing for delayed entry. This total divides exactly into the area under each cause-specific cumulative incidence curve, giving the years lost to each cause. The same quantity for the general population was calculated from the 2022 England and Wales rates, weighted by the sex distribution of survivors alive at the index age, and the excess is the difference between the survivor and population totals. Confidence intervals were obtained by bootstrap with 500 resamples of the cohort.")
putdocx paragraph, style(Heading2)
putdocx text ("Two ways of counting lost years")
putdocx paragraph
putdocx text ("The two approaches give different totals because they count different years: the relative survival model counts all years to age 100 and gives 7.6 years lost at age 20, whereas the Andersen method counts only years before age 80 and gives 8.4. The first is quoted for life expectancy and the second for how the lost years divide between causes.")
putdocx paragraph, style(Heading2)
putdocx text ("Software")
putdocx paragraph
putdocx text ("Data preparation and tables were done in Stata 19; the relative survival models were fitted in R with the rstpm2 package and the cause decomposition with lillies.")


*---- landscape section for tables
putdocx sectionbreak, landscape margin(left, 0.6in) margin(right, 0.6in) margin(top, 0.7in) margin(bottom, 0.7in)


* ---- Table A
use `tblA', clear
addhdr "Stratum" "Attained age (yrs)" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table 1. Remaining life expectancy and loss in expectation of life among 5-year survivors of childhood cancer (all eras of diagnosis), compared with the general population of England and Wales, conditional on being alive at age 20, 30, 40 or 50")
putdocx table tA = data(lab str_age str_n str_exp str_surv str_lel str_plost), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tA(1,.), bold border(bottom)
putdocx table tA(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tA(.,1), halign(left)
putdocx table tA(.,2/7), halign(center)
putdocx table tA(.,1), width(20.3%)
putdocx table tA(.,2), width(8.1%)
putdocx table tA(.,3), width(12.3%)
putdocx table tA(.,4), width(15.5%)
putdocx table tA(.,5), width(16.6%)
putdocx table tA(.,6), width(13.7%)
putdocx table tA(.,7), width(13.5%)
putdocx paragraph
putdocx text ("Flexible parametric relative survival model (attained-age timescale, proportional excess hazards for cancer type, sex and decade of diagnosis). General population: death rates for England and Wales observed in 2022, applied at every age (period life table). Remaining life expectancy = area under the survival curve from the index age to age 100. 95% CI from 500 parametric simulations; population rates treated as fixed. Overall, men and women standardised to the cohort mix of cancer type and decade among survivors under follow-up at each age."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table 2 (period)
use `tblP', clear
addhdr "Stratum" "Attained age (yrs)" "Survivors under follow-up in 2013-2022 at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table 2. Period estimate: remaining life expectancy and loss in expectation of life among 5-year survivors of childhood cancer, using excess mortality observed in 2013-2022 only, conditional on being alive at age 20, 30, 40 or 50")
putdocx table tP = data(lab str_age str_n str_exp str_surv str_lel str_plost), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tP(1,.), bold border(bottom)
putdocx table tP(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tP(.,1), halign(left)
putdocx table tP(.,2/7), halign(center)
putdocx table tP(.,1), width(20.3%)
putdocx table tP(.,2), width(8.1%)
putdocx table tP(.,3), width(12.3%)
putdocx table tP(.,4), width(15.5%)
putdocx table tP(.,5), width(16.6%)
putdocx table tP(.,6), width(13.7%)
putdocx table tP(.,7), width(13.5%)
putdocx paragraph
putdocx text ("Same model form as Table 1 (restricted cubic spline of log attained age, 5 df; cancer type and sex; proportional excess hazards) fitted to follow-up between 1 January 2013 and 31 December 2022 only, each survivor entering at the later of five-year survival and 1 January 2013 (29,702 survivors, 1,614 deaths, 267,841 person-years, SMR 3.97). Decade of diagnosis omitted (determined by attained age within the window). Remaining life expectancy = area under the survival curve from the index age to age 100. The estimate assumes that the excess mortality observed at each age in 2013-2022 applies to all survivors as they reach that age. Overall, men and women standardised to the cancer type and sex mix of survivors under follow-up at each age."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table B
use `tblB', clear
addhdr "Stratum" "Attained age (yrs)" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table 3. Remaining life expectancy and loss in expectation of life by decade of diagnosis, conditional on being alive at age 20, 30, 40 or 50")
putdocx table tB = data(lab str_age str_n str_exp str_surv str_lel str_plost), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tB(1,.), bold border(bottom)
putdocx table tB(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tB(.,1), halign(left)
putdocx table tB(.,2/7), halign(center)
putdocx table tB(.,1), width(20.3%)
putdocx table tB(.,2), width(8.1%)
putdocx table tB(.,3), width(12.3%)
putdocx table tB(.,4), width(15.5%)
putdocx table tB(.,5), width(16.6%)
putdocx table tB(.,6), width(13.7%)
putdocx table tB(.,7), width(13.5%)
putdocx paragraph
putdocx text ("Same model as Table 1. Survivors diagnosed in 1990-99 and 2000-06 had been followed to a maximum age of about 48 and 38 years respectively, so their estimates at ages 40 and 50 are extrapolations of the model and should be read as projections."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table C
use `tblC', clear
addhdr "Era of diagnosis" "Cancer type" "Attained age (yrs)" "Survivors alive at this age (n)" "General population: remaining years of life (age reached)" "Survivors: remaining years of life and 95% CI (age reached)" "Years of life lost (95% CI)" "% of remaining life lost (95% CI)" "Oldest age observed (% of survivors' remaining life beyond it)"
putdocx paragraph, style(Heading2)
putdocx text ("Table 4. Remaining life expectancy and loss in expectation of life by childhood cancer type for survivors diagnosed 1990-2006 and 1980-89 (model with a cancer type by decade interaction), conditional on being alive at age 20, 30 or 40")
putdocx table tC = data(str_era lab str_age str_n str_exp str_surv str_lel str_plost str_obs), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tC(1,.), bold border(bottom)
putdocx table tC(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tC(.,1/2), halign(left)
putdocx table tC(.,3/9), halign(center)
putdocx table tC(.,1), width(10%)
putdocx table tC(.,2), width(15%)
putdocx table tC(.,3), width(7%)
putdocx table tC(.,4), width(10%)
putdocx table tC(.,5), width(12.5%)
putdocx table tC(.,6), width(13.5%)
putdocx table tC(.,7), width(11%)
putdocx table tC(.,8), width(10%)
putdocx table tC(.,9), width(11%)
putdocx paragraph
putdocx text ("Every cell in this table extrapolates beyond the oldest attained age yet observed for that era and cancer type (last column), under the assumption that the excess hazard of each era-type combination keeps the same proportional shape at older ages. The interaction model fitted better than the main-effects model used for Tables 1 and 3 (AIC 65,756 vs 65,969)."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table D1
use `tblD1', clear
addhdr "Stratum" "Index age" "Upper age" "Survivors alive at index age (n)" "Survivors: remaining years of life before upper age (95% CI)" "General population: remaining years before upper age" "Survivors: years lost before upper age (95% CI)" "General population: years lost before upper age" "Excess years lost by survivors (95% CI)"
putdocx paragraph, style(Heading2)
putdocx text ("Table 5. Life years lost before age 80 (before age 60 for decade of diagnosis) by 5-year survivors of childhood cancer and by the general population, conditional on being alive at the index age")
putdocx table tD1 = data(lab str_age str_tau str_n str_le_surv str_le_pop str_lyl_surv_total str_lyl_pop str_excess), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tD1(1,.), bold border(bottom)
putdocx table tD1(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tD1(.,1), halign(left)
putdocx table tD1(.,2/9), halign(center)
putdocx table tD1(.,1), width(17%)
putdocx table tD1(.,2), width(6.5%)
putdocx table tD1(.,3), width(6.5%)
putdocx table tD1(.,4), width(10%)
putdocx table tD1(.,5), width(13%)
putdocx table tD1(.,6), width(12%)
putdocx table tD1(.,7), width(12%)
putdocx table tD1(.,8), width(11%)
putdocx table tD1(.,9), width(12%)
putdocx paragraph
putdocx text ("Non-parametric estimates (lillies, Andersen decomposition) with 500 bootstrap resamples. General population: death rates for England and Wales observed in 2022 (period life table), weighted by the sex distribution of survivors alive at the index age. * = no survivor in this stratum was followed to the upper age, so the cumulative incidence was carried flat and years lost are understated. Decade of diagnosis uses an upper age of 60 because later decades have not reached 80."), font("Arial Narrow", 8)
putdocx pagebreak

* ---- Table D2
use `tblD2', clear
addhdr "Stratum" "Index age" "Upper age" "All causes" "Recurrence or progression" "Subsequent primary neoplasm" "Circulatory" "Respiratory" "External" "Infection" "Other causes"
putdocx paragraph, style(Heading2)
putdocx text ("Table 6. Survivors' life years lost before the upper age, decomposed by cause of death (years, 95% CI)")
putdocx table tD2 = data(lab str_age str_tau str_lyl_surv_total str_recur str_spn str_circ str_resp str_external str_infection str_other), headerrow(1) width(100%) layout(autofitwindow) border(all, nil) border(top) border(bottom)
putdocx table tD2(1,.), bold border(bottom)
putdocx table tD2(.,.), font("Arial Narrow", 8) valign(center)
putdocx table tD2(.,1), halign(left)
putdocx table tD2(.,2/11), halign(center)
putdocx table tD2(.,1), width(14%)
putdocx table tD2(.,2), width(6%)
putdocx table tD2(.,3), width(6%)
putdocx table tD2(.,4), width(9.5%)
putdocx table tD2(.,5), width(9.5%)
putdocx table tD2(.,6), width(9.5%)
putdocx table tD2(.,7), width(9.5%)
putdocx table tD2(.,8), width(9%)
putdocx table tD2(.,9), width(9%)
putdocx table tD2(.,10), width(9%)
putdocx table tD2(.,11), width(9%)
putdocx paragraph
putdocx text ("Cause-specific years sum to the all-causes column. Other causes include deaths of unknown cause (n=28) and all remaining ICD chapters. Subtracting the general-population years lost in Table 5 from the all-causes column gives the excess."), font("Arial Narrow", 8)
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
