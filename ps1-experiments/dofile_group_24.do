*******************************
*       PROBLEM SET 1         *
*         GROUP 24            *
*******************************
* Microeconometrics (20295)   *
* Academic Year 2024-2025     *
* Group Members:              *
*   - Stefano De Bianchi      *
*   - Francesco Mastidoro     *
*   - Van Anh Nguyen          *
*******************************

* ssc install outreg2
* ssc install lassopack
* ssc install ivreg2
* ssc install pdslasso
* ssc install ranktest
* ssc install randtreat, replace
* ssc install ritest, replace

global path "/Users/van/Downloads/"
global data "$path/data"
global temp "$path/temp_files"
global output "$path/output"

*---------------------------------------*
**************  QUESTION 1  *************
*---------------------------------------*

*--------------------------------------------------------------*
* Question 1.a : 
*--------------------------------------------------------------*
		
clear all
set more off

use "$data/jtrain2.dta", clear

local covars "age educ black hisp nodegree re74 re75"

matrix balcheck=(.,.,.,.,.,.)

local i = 1
foreach var of local covars {

    *We compute summary statistics for the control group (train == 0)
    quietly summarize `var' if train==0
    local mean_control = r(mean)
    local sd_control   = r(sd)
    local N_control    = r(N)
    
    *We compute summary statistics for the treated group (train == 1)
    quietly summarize `var' if train==1
    local mean_treated = r(mean)
    local sd_treated   = r(sd)
    local N_treated    = r(N)
    
    *difference (treated - control)
    local diff = `mean_treated' - `mean_control'
    
    *standard error of the difference:
    * SE = sqrt((sd_treated^2/N_treated) + (sd_control^2/N_control))
    local se_diff = sqrt((`sd_treated'^2/`N_treated') + (`sd_control'^2/`N_control'))
    
    *we create a row vector with these six statistics:
    matrix row = ( `mean_treated', `mean_control', `sd_treated', `sd_control', `diff', `se_diff' )
    
    *append the row to the matrix
    if `i' == 1 {
         matrix balcheck = row
    }
    else {
         matrix balcheck = balcheck \ row
    }
    
    local ++i
}

matrix rownames balcheck = age educ black hisp nodegree re74 re75
matrix colnames balcheck = Mean_Treated Mean_Control SD_Treated SD_Control Diff SE_Diff


matrix list balcheck

*we export the table to excel
putexcel set "$output/TABLE_1.xlsx", sheet("Balance_Matrix") replace

putexcel A1="Variable" B1="Mean_Treated" C1="Mean_Control" D1="SD_Treated" E1="SD_Control" F1="Diff" G1="SE_Diff"
putexcel A2="age" A3="educ" A4="black" A5="hisp" A6="nodegree" A7="re74" A8="re75"
putexcel B2=matrix(balcheck)

/*Based on the TABLE_1, for each variable, we look at whether the absolute value of the ratio between the difference in mean and the relative standard errors is greater or lower than 1.96 (so, we consider the 5% significant level).

We observe that, out of the 7 variables analysed, five are clearly balanced: Age, Education, Black, Real Earnings in 1974, Real Earnings in 1975. The variable "hispanic" is borderline, as it is close to significance. The variable "nodegree" is clearly imbalanced, with the treated group having a significantly lower share of individuals without a degree than the control group.

This imbalance is expected based on the fact that the data is only a subset of the original sample. 

We conclude that the two groups are largely comparable.*/

*--------------------------------------------------------------*
* Question 1.b : 
*--------------------------------------------------------------*

*we perform the "classic" regression analysis
regress re78 train, vce(robust)  

*now we have to save estimates and the standard error of the coefficient on train as scalars
scalar b_train = _b[train]
scalar se_train = _se[train]
display "Coefficient on train: " b_train
*Coefficient on train: 1.7943431

*here the SE
display "Standard error: " se_train
*Standard error: .63285355

/*The coefficient of 1.794 (on train) indicates that individuals who participated in the training program (treated) earned on average about 1.794$ more (indexed at the 1982 US price level) in 1978 than those who did not receive the training (control group), ceteris paribus. Because the SE is relatively small (.633) and the p-value is 0.005, this difference is statistically significant suggesting that the training program is associated with positive effect on 1978 earnings, even if a small one.*/

*--------------------------------------------------------------*
* Question 1.c : 
*--------------------------------------------------------------*

preserve

local x_1 "train"
qui reg re78 `x_1', vce(robust)
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (1) replace dta

local x_1 "train"
local x_2 "age educ black hisp"
reg re78 `x_1' `x_2', vce(robust)
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (2) append dta

local x_1 "train"
local x_2 "age educ black hisp"
local x_3 "re74 re75"
reg re78 `x_1' `x_2' `x_3' , vce(robust) 
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (3) append dta

use "Table_2_dta"
export excel using "$output/TABLE_2.xlsx", replace 

restore

/*Comment: Based on these regressions, the estimated coefficient on train remains positive, statistically significant, and of roughly the same magnitude (going from 1.794 to 1.686 to 1.680) after adding covariates. In other words, controlling for age, education, race, ethnicity, and prior earnings does not materially change neither the sign nor the size of the treatment effect estimate. This suggests that the result is not particularly sensitive to the introduction of those covariates.*/

*--------------------------------------------------------------*
* Question 1.d : 
*--------------------------------------------------------------*


*baseline regression from point c
reg re78 train age educ black hisp re74 re75

dfbeta, stub(dfbeta)
rename dfbeta1 influence_train

*sort
sort influence_train

*ranking variable
gen rank = _n

count
local N = r(N)

*removal of the 3 most extreme observations (lowest and highest)
reg re78 train age educ black hisp re74 re75 if rank > 3 & rank <= `N' - 3, vce(robust)
outreg2 using "Table_3", ctitle("Removing highest and lowest 3") replace dta

*removal of the 5 most extreme observations (lowest and highest)
reg re78 train age educ black hisp re74 re75 if rank > 5 & rank <= `N' - 5, vce(robust)
outreg2 using "Table_3", ctitle("Removing highest and lowest 5") append dta

*removal of the 10 most extreme observations (lowest and highest)
reg re78 train age educ black hisp re74 re75 if rank > 10 & rank <= `N' - 10, vce(robust)
outreg2 using "Table_3", ctitle("Removing highest and lowest 10") append dta

use "TABLE_3_dta", clear
export excel using "$temp/Table_I.xlsx", replace

/* As we remove more observations with extreme dfbeta values (both the lowest and highest), the coefficient on train declines from the initial value of 1.680 in the baseline regression to 1.358 (removing the most 3 extreme cases) to 1.224
(removing the 5 most extreme cases) to 0.889 (removing the 10 most extreme cases). Therefore, the estimated effect of training on re78 is sensitive to influential observations (i.e., its magnitude decreases), suggesting that the most extreme observations are driving a portion of the estimated effect in the whole sample. Nonetheless, the effect remains statistically significant.*/

*---------------------------------------*
**************  QUESTION 2  *************
*---------------------------------------*

*--------------------------------------------------------------*
* Question 2.a :
*--------------------------------------------------------------*

clear all
set more off
use "$data/jtrain3.dta", clear
	   
* Define the full list with nodegree included in the desired order
local covars2 "age educ black hisp nodegree re74 re75" //nodegree is not present in the current dataset

* Initialize an empty matrix for the balance table
matrix balcheck3 = 1

local i = 1
foreach var of local covars2 {
    * Check if the variable exists in the dataset.
    capture confirm variable `var'
    if (_rc != 0) {
         * Variable not found (e.g. nodegree); create a row of missing values.
         matrix row = J(1,6,.)
    }
    else {
         * Calculate summary statistics for controls (treated==0)
         quietly summarize `var' if train==0
         local mean_control = r(mean)
         local sd_control   = r(sd)
         local N_control    = r(N)
         * Calculate summary statistics for treated (treated==1)
         quietly summarize `var' if train==1
         local mean_treated = r(mean)
         local sd_treated   = r(sd)
         local N_treated    = r(N)
         * Compute difference and its standard error
         local diff = `mean_treated' - `mean_control'
         local se_diff = sqrt((`sd_treated'^2/`N_treated') + (`sd_control'^2/`N_control'))
         * Build a row vector for this variable
         matrix row = ( `mean_treated', `mean_control', `sd_treated', `sd_control', `diff', `se_diff' )
    }
    
    * Append this row to the balance matrix
    if `i' == 1 {
         matrix balcheck3 = row
    }
    else {
         matrix  balcheck3 =  balcheck3 \ row
    }
    
    local ++i
}

* Set row and column names to match TABLE 1 from Question 1
matrix rownames  balcheck3 = age educ black hisp nodegree re74 re75
matrix colnames  balcheck3 = Mean_Treated Mean_Control SD_Treated SD_Control Diff SE_Diff

* Display the matrix in Stata's Results window for verification
matrix list  balcheck3


matrix rownames balcheck3 = age educ black hisp nodegree re74 re75

putexcel set "$output/TABLE_1.xlsx", modify sheet("Balance_Matrix")
putexcel H1 = "Mean_Treated_2" I1 = "Mean_Control_2" J1 = "SD_Treated_2" K1 = "SD_Control_2" L1 = "Diff_2" M1 = "SE_Diff_2"
putexcel H2 = matrix(balcheck3)

*--------------------------------------------------------------*
* Question 2.b : 
*--------------------------------------------------------------*

use "$data/jtrain3.dta", replace
gen treated=.
set seed 88888
gen random=uniform()
sort random
egen random_order=rank(random)
qui sum random 
gen N =r(N)
replace treated=0 if random_order<=(N/2)
replace treated=1 if random_order>(N/2) & random_order<=N
	   
*Our try	   
/*we fix 5-digit seed
set seed 88888

gen random = uniform()
egen random_order = rank(random)

quietly summarize random
local N = r(N)

*we generate the "treated" variable, initially missing
gen treated = .

* Assign the first half (lowest random_order values) to control (0)
replace treated = 0 if random_order <= (`N'/2)

* Assign the remaining half to treatment (1)
replace treated = 1 if random_order > (`N'/2)*/

*--------------------------------------------------------------*
* Question 2.c : 
*--------------------------------------------------------------*

randtreat, gen(treated2)
pwcorr treated treated2, sig

*The correlation coefficient between treated2 and treated is -0.0045, with the p-value being 0.8166. Therefore, the correlation is essentially zero and not statistically significant.

*--------------------------------------------------------------*
* Question 2.d : 
*--------------------------------------------------------------*

local covars2 "age educ black hisp nodegree re74 re75"

matrix balcheck4 = 1

local i = 1
foreach var of local covars2 {
    capture confirm variable `var'
    if (_rc != 0) {
         matrix row = J(1,6,.)
    }
    else {
         *summary statistics for controls (treated == 0)
         quietly summarize `var' if treated==0
         local mean_control = r(mean)
         local sd_control   = r(sd)
         local N_control    = r(N)
         *summary statistics for treated (treated == 1)
         quietly summarize `var' if treated==1
         local mean_treated = r(mean)
         local sd_treated   = r(sd)
         local N_treated    = r(N)
         *difference and its standard error
         local diff = `mean_treated' - `mean_control'
         local se_diff = sqrt((`sd_treated'^2/`N_treated') + (`sd_control'^2/`N_control'))
         * Build a row vector with these six statistics
         matrix row = ( `mean_treated', `mean_control', `sd_treated', `sd_control', `diff', `se_diff' )
    }
    
    * to append this row
    if `i' == 1 {
         matrix balcheck4 = row
    }
    else {
         matrix balcheck4 = balcheck4 \ row
    }
    local ++i
}

matrix rownames balcheck4 = age educ black hisp nodegree re74 re75

matrix colnames balcheck4 = Mean_Treated_2 Mean_Control_2 SD_Treated_2 SD_Control_2 Diff_2 SE_Diff_2

matrix list balcheck4

putexcel set "$output/TABLE_1.xlsx", modify sheet("Balance_Matrix")
putexcel N1 = "Mean_Treated_3"  O1 = "Mean_Control_3"  P1 = "SD_Treated_3" Q1 = "SD_Control_3"  R1 = "Diff_3"  S1 = "SE_Diff_3"
putexcel N2 = matrix(balcheck4)

/*Our findings are consistent with our expectations. We look at whether all the variables are balanced between the two groups, by considering whether the absolute value of the ratio between the difference in mean and the relative standard errors is greater or lower than 1.96. We find that all variables are balanced between the two groups. This is expected given the randomic nature of the treatment assignment.

These results contrast with the imbalance of all variables (except "hispanic") between the groups in the original dataset, which contains observational data.  */

*--------------------------------------------------------------*
* Question 2.e : 
*--------------------------------------------------------------*

preserve
local x_1 "treated"
qui reg re78 `x_1', vce(robust)
count if e(sample) & treated == 0
local n_ctrl= r(N)
count if e(sample) & treated == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (randomised treatment 1) append dta

local x_1 "treated"
local x_2 "age educ black hisp"
reg re78 `x_1' `x_2', vce(robust)
count if e(sample) & treated == 0
local n_ctrl= r(N)
count if e(sample) & treated == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (randomised treatment 2) append dta

local x_1 "treated"
local x_2 "age educ black hisp"
local x_3 "re74 re75"
reg re78 `x_1' `x_2' `x_3', vce(robust) 
count if e(sample) & treated == 0
local n_ctrl= r(N)
count if e(sample) & treated == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (randomised treatment 3) append dta

use "Table_2_dta", clear
export excel using "$output/TABLE_2.xlsx", replace
restore

/* We find that the coefficient for "treated" is not statistically significant in any regression (it is -.950 in the first regression; -.572 in the second regression; -.470 in the third regression, with the p-value being greater than 0.05 in all three regressions). We expected this because of the random assignment of the treatment. Negative coefficients are expected in observational data for the evaluation of job training programs and similar (Lalonde 1995, Ashenflter and Card 1985, Angrist and Pischke 2009)
As we add variables to the regression, several of them become significant, so that observed characteristics significantly explain variations in re78, while the variable "treated" is statistically insignificant. */

*--------------------------------------------------------------*
* Question 2.f : 
*--------------------------------------------------------------*
preserve
local x_1 "train"
qui reg re78 `x_1', vce(robust)
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (observational control 1) append dta

local x_1 "train"
local x_2 "age educ black hisp"
reg re78 `x_1' `x_2', vce(robust)
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (observational control 2) append dta

local x_1 "train"
local x_2 "age educ black hisp"
local x_3 "re74 re75"
reg re78 `x_1' `x_2' `x_3', vce(robust) 
count if e(sample) & train == 0
local n_ctrl= r(N)
count if e(sample) & train == 1
local n_trt= r(N)
outreg2 using "Table_2", addstat("Number Treated",`n_trt', "Number Control",`n_ctrl') ctitle (observational control 3) append dta

use "Table_2_dta", clear
export excel using "$output/TABLE_2.xlsx", replace
restore

/* When comparing columns 1–3 with columns 7–9, the most interesting finding is the substantial shift in the estimated treatment effect. The treatment coefficient in column 1 is 1.794 and statistically significant at the 1% level, in column 7 it becomes -15.20 and is still statistically significant.

This change in sign and magnitude suggests that the observational estimates are more sensitive to the inclusion of control variables than the experimental estimates. Indeed once additional covariates are introduced, the treatment effect in the observational model gradually comes to a weaker (and at times statistically insignificant) positive value, whereas in the experimental model (columns 1–3) the coefficients remain relatively stable.

These differences are expected because the data in columns 1–3 come from a randomized experiment (jtrain2 file), where random assignment helps balance observed and unobserved characteristics across treatment groups. On the other side, the observational data (jtrain3 file) in columns 7–9 can suffer from selection biases, making estimates sensitive to which covariates are included. */


*---------------------------------------*
**************  QUESTION 3  *************
*---------------------------------------*

use "$data/jtrain2.dta", clear
 
*--------------------------------------------------------------*
* Question 3.a : Post-LASSO OLS Estimation					   *
*--------------------------------------------------------------*

* LASSO regression of re78 on the original covariates;
* (i.e. selection of most relevant predictors of re78).
rlasso re78 age educ black hisp re74 re75  
display "Selected variables for re78:" e(selected)
local sel_vars = e(selected)

* We now run OLS regression of re78 on train and the selected controls.
if "`sel_vars'" == "." {
	reg train 
}
else {
	reg re78 train `sel_vars'
}
	* No Variables selected
/*
The fact that no controls were selected suggests that none of the  candidate covariates (age, educ, black, hisp, re74, re75) strongly predict the outcome re78 beyond the treatment variable. This may imply that the covariates are well-balanced or that the lasso penalty is too stringent. However caution is advised: post-LASSO OLS inference does not account for the uncertainty in the model selection process, potentially leading to underestimated standard errors.
*/

*--------------------------------------------------------------*
* Question 3b.1: Double Selection Procedure on Original Covariates *
*--------------------------------------------------------------*

* We performed double selection using pdslasso on the original variable list;
pdslasso re78 train (age educ black hisp re74 re75)
	* No Variables selected
/*
The double selection procedure did not select any additional controls beyond the initial set. This outcome indicates that the original covariates already provide a sufficient control for confounding. It also suggests that the treatment and control groups are likely balanced wrt these observable characteristics. Nevertheless, we must remain aware that the absence of selected variables might also reflect limitations in sample size or lasso's tuning parameter.
*/

* We check selection steps with rlasso for complete transparency:
* Step 1: LASSO on the outcome equation.
rlasso re78 age educ black hisp re74 re75
display "rlasso selected for re78:" e(selected)
local controls_re78 = e(selected)

* Step 2: LASSO on the treatment equation.
rlasso train age educ black hisp re74 re75
display "rlasso selected for train:" e(selected)
local controls_train = e(selected)

local union_controls ""
if "`controls_re78'" != "." {
    local union_controls "`controls_re78'"
}
if "`controls_train'" != "." {
    local union_controls "`union_controls' `controls_train'"
}

reg re78 train `union_controls'
	* No Variables selected

*--------------------------------------------------------------*
* Question 3b.2 Creating Expanded Covariates via Revised Dummies   *
*--------------------------------------------------------------*

 summarize age educ, detail
/*
Considerations based on the summary:
   - Age: Median = 24, 75th percentile = 28, 90th = 35.
     We define:
       • age_17_24:  Ages 17 to 24 (young group)
       • age_25_34:  Ages 25 to 34 (middle group)
       • age_35plus: Ages 35 and above (older group)

   - Education: Median = 10, 75th = 11, 90th = 12.
     We define:
       • educ_primary:       3–8 years (very low education)
       • educ_secondary:     9–11 years (incomplete secondary education)
       • educ_postsecondary: 12 or more years (high school completion or more)
*/

* Age groups *
gen age_17_24 = (age >= 17 & age <= 24)
gen age_25_34 = (age >= 25 & age <= 34)
gen age_35plus = (age >= 35)

* Education groups *
gen educ_primary       = (educ >= 3  & educ <= 8)
gen educ_secondary     = (educ >= 9  & educ <= 11)
gen educ_postsecondary = (educ >= 12)

* We run pdslasso using the original covariates plus the revised age and education dummies.
pdslasso re78 train (age_17_24 age_25_34 age_35plus educ_primary educ_secondary educ_postsecondary black hisp re74 re75)
	* No Variables selected.
/*
Even after incorporating categorical representations for age and education, the double selection procedure still does not identify any additional controls. This confirms that the extra flexibility offered by the dummies and their interactions does not improve the model's ability to predict re78 so reinforcing the notion of covariate balance.
*/

* Now include interaction terms between age and education dummies.
pdslasso re78 train (age_17_24 age_25_34 age_35plus educ_primary educ_secondary educ_postsecondary black hisp re74 re75 age_17_24#educ_primary    age_17_24#educ_secondary age_17_24#educ_postsecondary age_25_34#educ_primary    age_25_34#educ_secondary age_25_34#educ_postsecondary age_35plus#educ_primary   age_35plus#educ_secondary   age_35plus#educ_postsecondary)
	* No Variables selected.

* For the outcome equation.
rlasso re78 age_17_24 age_25_34 age_35plus  educ_primary educ_secondary educ_postsecondary black hisp re74 re75 age_17_24#educ_primary    age_17_24#educ_secondary    age_17_24#educ_postsecondary age_25_34#educ_primary    age_25_34#educ_secondary    age_25_34#educ_postsecondary age_35plus#educ_primary   age_35plus#educ_secondary   age_35plus#educ_postsecondary
global selvars_re78 = e(selected)

* For the treatment equation.
rlasso train age_17_24 age_25_34 age_35plus educ_primary educ_secondary educ_postsecondary black hisp re74 re75 age_17_24#educ_primary    age_17_24#educ_secondary    age_17_24#educ_postsecondary  age_25_34#educ_primary    age_25_34#educ_secondary    age_25_34#educ_postsecondary age_35plus#educ_primary age_35plus#educ_secondary   age_35plus#educ_postsecondary
global selvars_train = e(selected)

* Final OLS regressions combining the union of selected variables.
regress re78 train `selvars_re78' `selvars_train'
regress re78 train `selvars_re78'
	*No Variables selected. 
/*
Our diagnostics confirm that even after expanding the variable set with dummies and interactions, the lasso selection remains unchanged. This further supports the robustness of the original model specification and suggests that unobserved heterogeneity is unlikely to be driven by the expanded covariates.
*/

* Incorporate additional variables (e.g., married, nodegree, mosinex, etc.) along with
* interactions between the revised age/education dummies and these additional covariates.
pdslasso re78 train (age_17_24 age_25_34 age_35plus educ_primary educ_secondary educ_postsecondary black hisp married nodegree mosinex c.re74 c.re75 age_17_24#black age_17_24#hisp age_17_24#married age_17_24#nodegree age_17_24#mosinex age_17_24#c.re74 age_17_24#c.re75 age_25_34#black age_25_34#hisp age_25_34#married age_25_34#nodegree age_25_34#mosinex age_25_34#c.re74 age_25_34#c.re75 age_35plus#black age_35plus#hisp age_35plus#married age_35plus#nodegree age_35plus#mosinex age_35plus#c.re74 age_35plus#c.re75 educ_primary#black educ_primary#hisp educ_primary#married educ_primary#nodegree educ_primary#mosinex educ_primary#c.re74   educ_primary#c.re75 educ_secondary#black educ_secondary#hisp educ_secondary#married educ_secondary#nodegree educ_secondary#mosinex educ_secondary#c.re74 educ_secondary#c.re75 educ_postsecondary#black educ_postsecondary#hisp educ_postsecondary#married educ_postsecondary#nodegree educ_postsecondary#mosinex educ_postsecondary#c.re74 educ_postsecondary#c.re75)
	* No Controls selected.



*---------------------------------------*
**************  QUESTION 4  *************
*---------------------------------------*
*---------------------------------------------------------------------*
* 4.a Under which conditions, allowing for heterogeneous treatment    *
* 	  effects, is Neyman's inference unbiased?						  *
*---------------------------------------------------------------------*
/*  In a randomized controlled trial, the difference in the sample average
    outcomes for the treatment and control groups is an unbiased estimator 
    of the Average Treatment Effect (hereafter: ATE), even when treatment effects 
    are heterogeneous, provided that random assignment is truly random.
    This entails that treatment assignment is independent of potential outcomes.
    
    For the Neyman standard errors to be unbiased, the usual assumption 
    is that our sample can be considered as randomly drawn from an 
    infinite population, and that we aim to conduct inference on 
    the population level ATE. */
	

*---------------------------------------------------------------------*
* 4.b Describe Fisher's inference and replicate section 4.1 of Athey  *
*     and Imbens (2017) in Stata. Do you arrive at their same p-value?*
*     If not, why? 							                          *
*---------------------------------------------------------------------*

use "$data/jtrain2.dta", clear




* Heß' Code for Reference
* ritest train _b[train]: reg re78 train
* ritest train _b[train], reps(10000): reg re78 train


local repetitions = 10000

matrix M = J(`repetitions', 1, .)

gen mean_differences = .

quietly {
    forvalues i = 1/`repetitions' {
        cap drop select sample uni_sel
        
        gen uni_sel = runiform()
        gsort uni_sel, generate(select)
        
        * Assign treatment based on random order:
        * Fixed number of treated to the upper 240 observations limit.
        gen sample = .
        replace sample = 1 if select <= 240
        replace sample = 0 if select > 240
        
        sum re78 if sample == 1
        scalar mean_treated = r(mean)
        
        sum re78 if sample == 0
        scalar mean_control = r(mean)
        
        mat M[`i', 1] = mean_treated - mean_control
    }
}

matrix list M

*-- Compute the proportion of permutations where the absolute mean difference  is at least as extreme as 1.79 s. Reference --*
scalar as_large = 0
forvalues i = 1/`repetitions' {
    if abs(M[`i',1]) >= 1.79 {
        scalar as_large = as_large + 1
    }
}

scalar p_value = as_large / `repetitions'
display "p-value: " p_value

* Our expected p-value is approximately 0.0044, which is coherent with the reference value of 0.0044.

/* Reference Text from Athey & Imbens :
To calculate the p-value associated with this difference of 1.79, we reassign the treatment, keeping the number of treated and control units fixed at 185 and 240, respectively. Given the reassigned treatment, we calculate what the value of the statistic would have been. Although the observed outcomes do not change for any unit under the null hypothesis, the value of the statistic changes because who is in the treatment group and who is in the control group changes. 

Repeating this many times, we calculate the fraction of reassignment vectors that leads to a statistic that is at least as large as 1.79 in absolute value. The p-value associated with this statistic is 0.0044, suggesting we should clearly reject the null hypothesis that the program had no effect on earnings whatsoever.
*/

/*
The custom permutation test implemented above emulates Fisher's idea of testing the sharp null hypothesis by randomly reassigning the treatment status and computing the difference in means for each permutation. The resulting p-value (approximately 0.0044) aligns with the reference value from Athey and Imbens (2017), confirming that the observed treatment effect is statistically significant under the randomization inference framework.
*/

*---------------------------------------------------------------------*
* (c) LaLonde (1986) randomization plan and critique of Athey & Imbens *
*---------------------------------------------------------------------*
/*
In LaLonde's (1986) study, the random assignment was likely organized at the 
site level rather than across the entire pooled sample. By reassigning treatment
status for the entire dataset, Athey & Imbens's (2017) Fisherian inference 
illustration may not fully capture the original experimental design structure.

Site-level randomization introduces stratification that can limit extreme 
allocations (e.g., all treated units coming from a single site), which in turn 
affects the distribution of test statistics and can change the resulting p-values.
Hence applying a full-sample Fisher randomization test may not perfectly 
represent the actual randomization scheme used in the NSW experiment. 
*/


*---------------------------------------*
**************  QUESTION 4.d1  **********
*---------------------------------------*
/*
The standard Stata method (HC1) calculates heteroskedasticity-consistent standard 
errors by estimating the asymptotic variance of the OLS coefficients using the 
diagonal matrix of squared residuals (S^2) in place of sigma^2, 
and multiplying by a degrees-of-freedom adjustment factor, n/(n - k). 
HC1 ensures consistency by employing S^2, a consistent estimator of the error variance sigma^2.

Alternatively, we can define:
    X  = matrix of covariates
    H  = projection matrix, H = X (X'X)^(-1) X'
    h_ii = the ith diagonal element of H.

Under HC3, each squared residual e_i^2 is adjusted by the factor [1/(1 - h_ii)]^2. 
This modification helps mitigate the influence of outliers and is particularly 
useful in smaller samples (<= 250 observations) or in the presence of pronounced heteroskedasticity.
*/

*---------------------------------------*
*********  QUESTION 4.d2 & d3  **********
*---------------------------------------*

foreach vce in robust hc3 bootstrap {    
    if "`vce'" == "bootstrap" {
        local vce_text "bootstrap, reps(1000)"
    }
    else {
        local vce_text "`vce'"
    }
    
    if "`vce'" == "robust" {
        local label_prefix "Robust SE"
    }
    else if "`vce'" == "hc3" {
        local label_prefix "HC3 SE"
    }
    else if "`vce'" == "bootstrap" {
        local label_prefix "Bootstrap SE"
    }
    

* Table 4: Standard regression *

    use "$data/jtrain2.dta", replace
    
    quietly {
        local i = 1
        foreach cov in "train" "train age educ black hisp" "train age educ black hisp re74 re75" {
            reg re78 `cov', vce(`vce_text')
            count if e(sample) & train == 0
            local n_ctrl = r(N)
            count if e(sample) & train == 1
            local n_trt = r(N)
            
            * For robust, use "replace" only for the first model; for others (and for hc3/bootstrap) use append.
            if `i' == 1 & "`vce'" == "robust" {
                local outopt "replace"
            }
            else {
                local outopt "append"
            }
            
            outreg2 using "$temp/TABLE_4", addstat("Number Treated", `n_trt', "Number Control", `n_ctrl') ctitle("`label_prefix' SE `i'") `outopt' dta
            local ++i
        }
    }
    
    use "$temp/Table_4_dta", clear
    export excel using "$output/TABLE_4_`vce'", replace
    
* Table 5: Influence diagnostics section *

    use "$data/jtrain2.dta", replace
    reg re78 train age educ black hisp re74 re75
    dfbeta, stub(dfbeta1)
    rename dfbeta11 influence_train
    sort influence_train
    hist influence_train
    
    local i = 1
    foreach range in " _n < _N - 3 & _n > 2" " _n < _N - 5 & _n > 4" " _n < _N - 10 & _n > 9" {
        preserve
        keep if`range'
        reg re78 train age educ black hisp re74 re75, vce(`vce_text')
        
        if `i' == 1 & "`vce'" == "robust" {
            local outopt "replace"
        }
        else {
            local outopt "append"
        }
        
        outreg2 using "$temp/Table_5", ctitle("`label_prefix' SE `i'") `outopt' dta
        restore
        local ++i
    }
    
    use "$temp/Table_5_dta", replace
    export excel using "$output/TABLE_5_`vce'", replace
}


/*
Bootstrapping is a non-parametric technique for estimating standard errors by 
repeatedly resampling from the observed data. The assumption is that the sample 
adequately represents the population in terms of the distribution of the 
variable of interest. Repeated sampling and re-estimation yield an empirical 
distribution of the statistic, from which we derive its variance and standard deviation. 
Provided the sample is representative, the standard deviation of these bootstrap 
estimates serves as a valid SE.
*/

/*
The regression results across the three methods (robust, HC3, and bootstrap) yield nearly identical coefficient estimates for the training program, while the standard errors show slight variations. The small differences in standard errors, especially between HC1 (robust) and HC3, are expected in larger samples, as HC3 is primarily designed to adjust for potential small sample bias and high leverage points. In our analysis, the consistency across methods reinforces the robustness of the estimated treatment effect, supporting the findings from the Data Colada discussion that differences in SE estimation should be minimal when the sample size is sufficiently large."
*/

*---------------------------------------*
**************  QUESTION 4.d4  **********
*---------------------------------------*
/*
When we use different heteroskedasticity corrections (HC1 or HC3), the point 
estimates of the coefficients remain mostly unchanged. We see that once controls 
are included, the statistical significance drops from the 1% to the 5% level. 
As expected, the standard errors differ slightly, with HC1 and HC3 standard 
errors being quite similar. This matches the observation in the Data Colada post 
that with a sufficiently large sample size (e.g., above 250), HC1 and HC3 should 
not differ appreciably. HC3 is designed to down-weight outliers with high variance 
(Long & Ervin, 2000), but because outliers do not exert a large influence on this 
sample, the impact of HC3 is minimal.

Similarly, the bootstrap procedure shows only small changes in standard errors 
and p-values, underscoring the robustness of our baseline estimates. Because 
bootstrapping is less reliant on parametric assumptions or the Central Limit 
Theorem, these results indicate that the estimated effect of the NSW program on 
earnings is stable across multiple methods of inference.
*/

*---------------------------------------*
**************  REFERENCE (other than ones given in ps1 file)  **********
*---------------------------------------*
/*Ashenfelter, Orley A., and David Card (1985): Using the Longitudinal Structure of Earnings to Estimate the E¤ect of Training Programs,The Review of Economics and Statistics, 67, 648660.
Angrist, Joushua D.; and Pischke J.S. (2009): Mostly Harmless Econometrics: an empiricist's companion, Princeton University Press, 16.
LaLonde, Robert (1995): The Promise of Public Sector-Sponsored Training Programs, Journal of Economic Perspectives, 93, 14968.

*\
