/*==============================================================================
TABLE 1 - COHORT CHARACTERISTICS

MODIFIED BY HAMA - 16/12/2026
Leukaemia split into AML and except-AML; removed mean/median and rt rows; tidied labels
=============================================================================*/

version 16
cap: erase "$temp/tab1_pcsf.xls"
pause


local cod allcauses 

use  "$temp/x-mort3-prepforstset" , clear
//TYPE OF CHILDHOOD CANCER (MEDICCC), leukaemia split into AML and except-AML
//MODIFIED BY HAMA 16/12/26 - new local version of diag, only changed in this do-file
drop diag
gen diag = .
replace diag = 1 if inrange(mediccc, 11, 15) & mediccc!=12 //12=AML
replace diag = 2 if mediccc==12
replace diag = 3 if mediccc==21
replace diag = 4 if mediccc==22
replace diag = 5 if inrange(mediccc, 31, 36)
replace diag = 6 if mediccc==41
replace diag = 7 if mediccc==51 & genretino==1
replace diag = 8 if mediccc==51 & genretino==0
replace diag = 9 if mediccc==61
replace diag = 10 if inrange(mediccc, 81, 85)
replace diag = 11 if inrange(mediccc, 91, 95)
replace diag = 12 if inlist(mediccc, 23, 24, 25, 42, 62, 63, 71, 72, 73) | ///
    inrange(mediccc, 101, 122) | mediccc==292
//NB: check with Dave what mediccc 292 is

label define ldiag 1 "Leukaemia (except AML)" 2 "AML" 3 "Hodgkin lymphoma" ///
    4 "Non-Hodgkin lymphoma" 5 "CNS tumour" 6 "Neuroblastoma" ///
    7 "Heritable retinoblastoma" 8 "NH-retinoblastoma" ///
    9 "Wilms tumour" 10 "Bone sarcoma" 11 "Soft-tissue sarcoma" 12 "Other", replace
label values diag ldiag
label var diag "Type of childhood cancer"

count if diag==.   //should be 0
tab diag
stset dox, fail(`cod'==1) id(indexno) origin(dob) entry(doe) scale(365.25)


//attained age 
stsplit attage , at(0 20(10)60 110) after(time=dob)
label var attage "attained age (categorical)"

//followup time
stsplit fu , at(0 10(10)40 )  after(time=doe) trim  //Survdate is constant, doe is not
label var fu "time since diagnosis (categorical)"

//WRONG 
gen fux = (dox-fptdate)/365.25
label var fux "time since diagnosis (continuous)"

//age at each exit (take last one!)
*gen agex = (dox-dob)/365.25
*label var agex "Attained age (continuous)"




stvary sex diag doe //check these variables do not vary
assert  r(varies) ==  0

tempfile dataset
save `dataset' , replace



*-------------------------------------------------------------------------------
* VARIABLES REPORTED IN TABLE
*-------------------------------------------------------------------------------
#delimit ;
local table1opts sex cat\diag cat\
agedxcat cat\
decdxcat cat\
attage cat\
fu cat ;
#delimit cr

*===============================================================================
* TABLE1 APPROACH
*===============================================================================
use `dataset' , clear
bysort indexno: keep if _n==_N //need to keep last record
sum indexno
assert `r(N)' ==  34488

*keep only above age 50
*keep if attage >= 50 

*keep if decdxcat==1

//COHORT CHARACTERISTICS (TABLE1_MC for continuous outcomes )
table1, format(%2.1f) missing vars(`table1opts') saving("$temp/tab1_pcsf.xls" , sheet(overall) replace)

//EVENTS - BY SURVIVOR
use `dataset' if _d==1 , clear
*bysort pcsfid:  keep if _N>1
bysort indexno: keep if _n==_N //if more than one digestive per individual
table1  ,  vars(`table1opts') format(%2.1f)  miss saving("$temp/tab1_pcsf.xls", sheet(survivors)) 

//EVENTS ALL
use `dataset' if _d==1 , clear
*bysort pcsfid:  keep if _N>1
*bysort pcsfid: keep if _n==_N //if more than one digestive per individual
table1  ,  vars(`table1opts') format(%2.1f)  miss saving("$temp/tab1_pcsf.xls", sheet(events)) 


exit

