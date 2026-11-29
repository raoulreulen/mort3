/*==============================================================================
 LIFE EXPECTANCY DOCUMENT: results text + LEL tables (A-C) + life years lost
 by cause + the four related figures.
 Inputs : $output/table_lel.docx, table_lyl_bycause.docx, fig_lel_bydiag.png,
          fig_lel_bydiag_1990plus.png, fig_le_bydecade.png, fig_lyl_bycause.png
 Output : $od/manuscript/late death v3 - life expectancy v1.0 <date>.docx
 RCR (Claude-assisted) 29 Nov 2026
==============================================================================*/
do "/Users/raoulreulen/Documents/GitHub/mort3/mort3-00c-rr-setwd-mac.do"

local date : display %tdDDMonCCYY date("`c(current_date)'", "DMY")
local outfile "$od/manuscript/late death v3 - life expectancy v1.0 `date'.docx"

putdocx clear
putdocx begin, font("Arial Narrow", 11)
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
putdocx text ("Table D, Figure 4"), bold
putdocx text ("). The balance shifted with age. Years lost to recurrence fell from 2.6 at age 20 to 0.6 at age 50, whereas years lost to subsequent neoplasms (2.9 at 50) and circulatory disease (1.7 at 50) declined much less, so that from age 30 onwards subsequent neoplasms were the largest single source of lost life. Men and women lost the same total, but men lost more years to circulatory disease (2.6 vs 2.0) and external causes (0.9 vs 0.4). By cancer type, survivors of central nervous system tumours lost 18 years before 80, split between recurrence and subsequent neoplasms, and survivors of heritable retinoblastoma lost 18 years, almost all to subsequent neoplasms. Among survivors diagnosed in the 1990s and 2000s the years lost before 60 were less than half those of earlier decades, with recurrence the only component that fell appreciably.")

putdocx pagebreak
putdocx save "`outfile'", replace

* tables
putdocx append "`outfile'" "$output/table_lel.docx", saving("`outfile'", replace)
putdocx append "`outfile'" "$output/table_lyl_bycause.docx", saving("`outfile'", replace)

* figures
putdocx clear
putdocx begin, font("Arial Narrow", 10) landscape
local i = 1
foreach f in fig_lel_bydiag fig_lel_bydiag_1990plus fig_le_bydecade fig_lyl_bycause {
	putdocx paragraph, style(Heading2)
	putdocx text ("Figure `i'")
	putdocx paragraph
	putdocx image "$output/`f'.png", width(9in)
	putdocx pagebreak
	local ++i
}
tempfile figdoc
putdocx save "`figdoc'.docx", replace
putdocx append "`outfile'" "`figdoc'.docx", saving("`outfile'", replace)
di as result "saved: `outfile'"
exit
