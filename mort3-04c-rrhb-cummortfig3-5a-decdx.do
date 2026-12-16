/*==============================================================================
FIGURES 3 TO 5b: CUMULATIVE MORTALITY BY DECADE OF DIAGNOSIS (DECDX)

PURPOSE
	For each cause of death (COD), this do-file:
	  1. Runs stcompet separately for each decdxcat level
	  2. Produces a cumulative incidence figure with one line per decade

REQUIRES
	- Globals: $temp
	- Datasets: $temp/x-mort3-prepforstset
	- Ado-files: stcompet

MODIFIED BY HAMA 16/12/26
- readable titles (no more code names) and labelled decades; 1980-1989
  instead of 1980-1991 (typo in the old label)
- y-axis: fixed top and step per cause as in Raoul's figures (ymax_/ytick_ locals at the top),
  automatic from the data if none set
- prints a table of cumulative mortality (%) at ages 20-70 per decade for each cause
- curves stop where fewer than minatrisk people are still at risk (the jumps
  at the end of the lines are only a few people)
- each figure stays open (named Figure3, Figure4, ...) and is saved as a png in $temp
- figure numbers: 3 = recur, 4 = spn, 5 = circulation (6 = cardiac, 7 = cerebrovascular if used)
- cod list: recur, spn, circulation, cardiac (cerebrovascular left out, only 14 deaths
  from 1990 onwards); cardiac merges 1990-1999 and 2000-2006 (6 deaths in the last decade)
Original figure 3 do-file by Raoul untouched, this is a modified copy
==============================================================================*/

local cod recur spn circulation cardiac
*local cod spn   // use this to test one cause first

local xtime 70

// Curves stop at the age where fewer than this many people are still at risk
// (set to 0 to switch this off)
local minatrisk 20

// Colours to cycle through for each decade (add more if needed)
local colours black blue red green dkorange purple

// Figure number for each cause (used for the window name and the png file name)
local fig_recur           3
local fig_spn             4
local fig_circulation     5
local fig_cardiac         6
local fig_cerebrovascular 7

// Readable names for the figure titles
local ttl_recur           "recurrence or progression"
local ttl_spn             "subsequent primary neoplasm"
local ttl_circulation     "circulatory disease"
local ttl_cardiac         "cardiac disease"
local ttl_cerebrovascular "cerebrovascular disease"

// y-axis as in Raoul's figures: top and step for each cause.
// Leave a cause out (or delete its line) to use the automatic axis instead.
local ymax_recur         30
local ytick_recur        5
local ymax_spn           26
local ytick_spn          2
local ymax_circulation   16
local ytick_circulation  2
local ymax_cardiac      16   // no figure from Raoul for cardiac, so automatic for now
local ytick_cardiac     2


*-------------------------------------------------------------------------------
* LOOP OVER EACH COD - one figure per COD
*-------------------------------------------------------------------------------
foreach x of local cod {

	// --- 2a. Load once, label the decades, recode, stset -----------------
	use "$temp/x-mort3-prepforstset", clear

	// Label the decades (decdxcat has no labels in the data)
	label define decdxcat 1900 "<1970" 1970 "1970-1979" 1980 "1980-1989" ///
		1990 "1990-1999" 2000 "2000-2006", replace
	label values decdxcat decdxcat

	// cardiac: only 6 deaths in 2000-2006, so merge 1990-1999 and 2000-2006
	if "`x'" == "cardiac" {
		replace decdxcat = 1990 if decdxcat == 2000
		label define decdxcat 1990 "1990-2006", modify
	}

	// Other COD coded as 2 = competing risk
	recode `x' (0=2) if allcauses == 1

	// stset on this cause of death
	stset dox, fail(`x'==1) id(indexno) origin(dob) entry(doe) scale(365.25)
	assert _st == 1

	// Extract value labels from decdxcat for legend
	levelsof decdxcat, local(decades)
	foreach d of local decades {
		local lbl`d' : label (decdxcat) `d'
	}

	// Log-rank test for heterogeneity across decades
	sts test decdxcat
	local chi2 = r(chi2)
	local df   = r(df)
	local pval = chi2tail(`df', `chi2')
	if `pval' < 0.001 {
		local pvaltxt "P<0.001"
	}
	else {
		local pvaltxt "P=`: di %4.2f `pval''"
	}

	// --- 2b. Run stcompet for each decade category ----------------------
	tempfile combined
	local first = 1

	foreach d of local decades {

		// Restore the master data each iteration (avoid re-reading from disk)
		preserve
		keep if decdxcat == `d'

		// Age after which fewer than `minatrisk' people are still at risk
		local cut = .
		if `minatrisk' > 0 {
			quietly count
			if r(N) > `minatrisk' {
				local pc = 100*(1 - `minatrisk'/r(N))
				quietly _pctile _t, p(`pc')
				local cut = r(r1)
			}
		}

		// Cumulative incidence with competing risks
		stcompet cuminc = ci, compet1(2)
		gen ci_`d' = cuminc * 100 if _d == 1
		keep if _d == 1
		keep ci_`d' _t
		drop if _t > `cut'
		sort _t

		// Stack all decades into one file
		if `first' {
			save `combined', replace
			local first = 0
		}
		else {
			append using `combined', force
			save `combined', replace
		}
		restore
	}

	// --- 2c. Build figure options dynamically from decade levels --------
	use `combined', clear

	// --- table of cumulative mortality (%) at key ages, one column per decade
	local ages 20 30 40 50 60 70
	local nd : word count `decades'
	local na : word count `ages'
	matrix T = J(`na', `nd', .)
	local rn
	local cn
	local r = 0
	foreach a of local ages {
		local ++r
		local rn `rn' age`a'
		local c = 0
		foreach d of local decades {
			local ++c
			quietly summarize ci_`d' if _t <= `a'
			if r(N) > 0 matrix T[`r', `c'] = r(max)
		}
	}
	foreach d of local decades {
		local cn `cn' dx`d'
	}
	matrix rownames T = `rn'
	matrix colnames T = `cn'
	display _newline "Cumulative mortality (%) by attained age: `ttl_`x''"
	display "dx1900 = <1970, dx1970 = 1970-79, dx1980 = 1980-89, dx1990 = 1990-99 (cardiac: 1990-2006), dx2000 = 2000-06"
	matlist T, format(%6.2f)

	// y-axis: top of the axis from the data (up to age xtime),
	// always one step above the highest point
	egen _cimax = rowmax(ci_*)
	quietly summarize _cimax if _t <= `xtime'
	local top = r(max)
	if      `top' <= 3  local ytick = 0.5
	else if `top' <= 12 local ytick = 1
	else if `top' <= 30 local ytick = 2
	else                local ytick = 5
	local ymax = (floor(`top'/`ytick') + 1) * `ytick'
	if `ytick' < 1 local yfmt "%3.1f"
	else           local yfmt "%2.0f"
	drop _cimax

	// use Raoul's axis if one is set for this cause
	if "`ymax_`x''" != "" {
		local ymax  `ymax_`x''
		local ytick `ytick_`x''
		if `ytick' < 1 local yfmt "%3.1f"
		else           local yfmt "%2.0f"
	}

	local civars
	local conn
	local clps
	local clws
	local clcs
	local legorder
	local k = 0

	foreach d of local decades {
		local ++k
		local civars   `civars' ci_`d'
		local conn     `conn' J
		local clps     `clps' solid
		local clws     `clws' med
		local col : word `k' of `colours'
		local clcs     `clcs' `col'
		local legorder `legorder' `k' "`lbl`d''"
	}


	// --- 2d. Draw figure ------------------------------------------------
	#delimit ;

	twoway

	/* CUMULATIVE INCIDENCE BY DECADE */
	(line `civars' _t if (_t>=10 & _t<=`xtime')
	, sort connect(`conn') clp(`clps') clw(`clws') clc(`clcs'))

		,

		/*LABELS*/
		xtitle("Attained age, years", size(small))
		ytitle("Cumulative mortality, %", size(small))
		ylabel(0(`ytick')`ymax', angle(0) format(`yfmt')) xlabel(10(5)`xtime')
		title("Deaths due to `ttl_`x'' by decade of childhood cancer diagnosis", size(small))

		/*LEGEND with p-value below last entry*/
		legend(on order(`legorder')
		note("`pvaltxt' (log-rank)", size(small))
		ring(0) position(11) size(small) rowgap(0.1) cols(1))

		/*KEEP EACH FIGURE OPEN*/
		name(Figure`fig_`x'', replace)

	;
	#delimit cr

	// Save a png of each figure
	graph export "$temp/Figure`fig_`x''_`x'.png", name(Figure`fig_`x'') replace width(2400)

}
exit