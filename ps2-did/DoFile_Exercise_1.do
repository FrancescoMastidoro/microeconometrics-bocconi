/* Group number:24 */
/* Group composition: Stefano De Bianchi, Francesco Mastidoro, Van Anh Nguyen  */

/* Gets user name */
local user = c(username)
display "`user'"

/* Stores filepath conditionally */
if ("`user'" == "erick") {
    global filepath "/home/erick/TEMP/"
}

if ("`user'" == "francescomastidoro") {
    global filepath "/Users/francescomastidoro/Library/Mobile Documents/com~apple~CloudDocs/Bocconi/Corsi - 1 anno/Second semester/Microeconometrics/Problem_Set_II/Output"
}

*ssc install diff
*ssc install twowayfeweights
*ssc install gtools
*ssc install bacondecomp
*ssc install reghdfe, replace
*ssc install ftools, replace
*ssc install coefplot, replace
*ssc install avar, replace
*ssc install eventstudyinteract, replace

use "$filepath/pset_4.dta", clear

/* Question A */

/* The variable "stpop" reports the total population for each U.S. state. This information is necessary to weight our descriptive statistics and regression analyses, ensuring that larger states have a proportionally greater influence, following Wolfers (2006).

Four weighting procedures are allowed in Stata: frequency weights (fweight), analytic weights (aweight), probability weights (pweight), and importance weights (iweight) (Dupraz, 2013). Since "div_rate", is already a state-level average (divorces per 1,000 people), we treat each observation as a summary statistic based on a sample of size equal to the state population. In this context, the most appropriate weighting method is analytic weights ([aweight=stpop]): this method not only reflects that a larger state contributes a more precise average (and therefore should be weighted more) but it's also efficient and aligns with the notion that our unit of analysis is the state.

A useful point to notice is that, while analytic weights and frequency weights ([fweight=stpop]) deliver the same coefficient estimates, they differ in how they compute standard errors. For analyses based on state averages, we reckon analytic weights provide a more conceptually appropriate framework. In doing so, our approach mirrors Wolfers (2006), who uses state population as an analytic weight in his panel data regressions and descriptive statistics to ensure proper representation of more populous states. */

/* Question B */
describe

gen reform = (lfdivlaw >= 1968 & lfdivlaw <= 1988)

preserve
    collapse (mean) div_rate [aweight=stpop], by(year reform)
    duplicates list year reform
    bysort year reform: drop if _n > 1
    sort year reform
    tempfile agg1
    save `agg1', replace
restore

preserve
use `agg1', clear
list year reform div_rate, sepby(year)
reshape wide div_rate, i(year) j(reform)

rename div_rate0 div_rate_c
rename div_rate1 div_rate_r

gen div_rate_diff = div_rate_r - div_rate_c

*first graph
twoway ///
    (line div_rate_r year, lwidth(medium) lcolor(black)) ///
    (line div_rate_c year, lwidth(medium) lcolor(gs12)) ///
    (line div_rate_diff year, lpattern(dash) lcolor(black)), ///
	xline(1969 1977, lpattern(solid) lcolor(black)) ///
	text(6.5 1973 "Reform period" "28 States adopted" "unilateral divorce", place(center) size(small) color(black)) ///
	yscale(range(0 7)) ///
    xtitle("Year") ///
    ytitle("Divorce Rate" "Divorces per 1,000 persons per year") ///
    xlab(, nogrid) ///
    xlabel(1956(2)1998, angle(45)) ///
	ylabel(1(1)6) ///
    legend(order(1 "Reform States" 2 "Control States" 3 "Difference in divorce rates") ///
           pos(6) ring(3) col(1) /// 
		   region(lcolor(black) lwidth(medium))) ///
    title("Figure 1: Average Divorce Rates in Reform and Control States (1956-1998)", pos(12) ring(3))

	graph export "$filepath/Plot_B1.png", replace

restore
preserve

gen reform2 = .
replace reform2 = 1 if (lfdivlaw >= 1969 & lfdivlaw <= 1973)
replace reform2 = 0 if (lfdivlaw == 2000)

gen div_rate_r2=div_rate if reform2==1
gen div_rate_c2=div_rate if reform2==0

drop if year>1978
collapse div_rate_r2 div_rate_c2 [aw=stpop], by (year)	

*second graph
twoway ///
    (line div_rate_r2 year, lwidth(medium) lcolor(black)) ///
    (line div_rate_c2 year, lwidth(medium) lcolor(gs12)), ///
	xline(1969, lpattern(dash) lcolor(black)) ///
    xtitle("Year") ///
    ytitle("Divorce Rate" "Divorces per 1,000 persons per year") ///
    xlab(, nogrid) ///
    xlabel(1956(2)1978, angle(45)) ///
    legend(order(1 "Reform States: reforms in 1969-1973" 2 "Control States: reforms in 2000") ///
           pos(6) ring(3) col(1) /// 
		   region(lcolor(black) lwidth(medium))) ///
    title("Figure 2: Average Divorce Rates in Reform and Control States (1956-1978)", ring(10))

	graph export "$filepath/Plot_B2.png", replace

restore
/* 
These graphs allow to evaluate visually the validity of the parallel trends assumption.
 
As one can see, before the introduction of unilateral divorce laws (i.e., pre-1969), 
divorce rates in both treatment and control states follow broadly similar trends, although they are consistently higher in treatment states.
The gap between the two groups of states remains relatively stable in the pre-reform period, suggesting that the parallel trends assumption may be plausible.
This observation supports the use of a DiD framework in subsequent analyses.
*/

/* Question C */

preserve

*We keep only the years of interest (1968 (pre) and 1978 (post))
keep if year == 1968 | year == 1978

*We keep only States that implemented the reform between 1969-1973 (treated) 
*and those that adopted it in 2000 (control group)
keep if (lfdivlaw >= 1969 & lfdivlaw <= 1973) | (lfdivlaw == 2000)

*We create a treatment group dummy
gen byte UNILATERAL = (lfdivlaw >= 1969 & lfdivlaw <= 1973)

*We create a posy-treatment (control) group dummy
gen byte POST = (year == 1978)

*We create an interaction term for DiD
gen POST_UNILATERAL = POST * UNILATERAL

*regression (i): pooled OLS regresion
reg div_rate POST_UNILATERAL POST [aweight=stpop], vce(robust)
outreg2 using "$filepath/Table_Question_C.xls", title("Table Question 1.C") label excel replace

*regression (ii): DiD specification
reg div_rate POST_UNILATERAL POST UNILATERAL [aweight=stpop], vce(robust)
outreg2 using "$filepath/Table_Question_C.xls", title("Table Question 1.C") label excel append

*alternative regression (factor variable version)
reg div_rate i.POST##i.UNILATERAL [aweight=stpop], vce(robust)
outreg2 using "$filepath/Table_Question_C.xls", title("Table Question 1.C") label excel append

*alternative regression (using 'diff' command for DiD)
diff div_rate, t(UNILATERAL) p(POST)
outreg2 using "$filepath/Table_Question_C.xls", title("Table Question 1.C") label excel append

/* 
The first regression estimates the effect of POST_UNILATERAL and POST without controlling for group (UNILATERAL) fixed effects. So, the  POST_UNILATERAL coefficient captures not only the treatment effect but also pre-existing differences between treatment and control states. This likely introduces an upward bias due to positive selection: as shown in the graph in part (a), treatment states had higher divorce rates already before the reform. This is reflected in the large, positive, and significant estimate for POST_UNILATERAL (≈ 1.70, p < 0.001).

On the other hand, as the second Regression (ii) adds the UNILATERAL dummy, it allows for group-specific fixed effects. In this case, the coefficient on POST_UNILATERAL isolates the average treatment effect under the parallel trends assumption. The estimate is close to zero (≈ –0.005, p ≈ 0.993), suggesting no significant effect of the reform on divorce rates between 1968 and 1978.

This result is confirmed using both factor-variable notation (`i.POST##i.UNILATERAL`) and the `diff` command, which deliver the same coefficient and significance level. In short, once we account for pre-existing differences between groups, we find no statistically significant short-run effect of unilateral divorce laws on divorce rates.
*/

/* Question D */

*empty matrix
matrix table_1 = J(3, 3, .)
    
    * For POST == 1 and UNILATERAL == 1 (Treated group in 1978)
    summarize div_rate if (UNILATERAL==1 & POST==1) [aweight=stpop]
    matrix table_1[1,1] = round(r(mean), 0.001)
    
    * For POST == 1 and UNILATERAL == 0 (Control group in 1978)
    summarize div_rate if (UNILATERAL==0 & POST==1) [aweight=stpop]
    matrix table_1[1,2] = round(r(mean), 0.001)
    
    * For POST == 0 and UNILATERAL == 1 (Treated group in 1968)
    summarize div_rate if (UNILATERAL==1 & POST==0) [aweight=stpop]
    matrix table_1[2,1] = round(r(mean), 0.001)
    
    * For POST == 0 and UNILATERAL == 0 (Control group in 1968)
    summarize div_rate if (UNILATERAL==0 & POST==0) [aweight=stpop]
    matrix table_1[2,2] = round(r(mean), 0.001)

matrix table_1[1,3] = table_1[1,1] - table_1[1,2]   // For POST==1
matrix table_1[2,3] = table_1[2,1] - table_1[2,2]   // For POST==0

matrix table_1[3,1] = table_1[1,1] - table_1[2,1]   // For UNILATERAL==1
matrix table_1[3,2] = table_1[1,2] - table_1[2,2]   // For UNILATERAL==0

matrix table_1[3,3] = table_1[3,1] - table_1[3,2]

matrix colnames table_1 = "UNILATERAL=1" "UNILATERAL=0" "Difference 2"
matrix rownames table_1 = "POST=1" "POST=0" "Difference 1"

putexcel set "$filepath/TABLE_1.xls", replace
putexcel A1 = "Table 1: Means and Differences-in-Differences", bold
putexcel A3 = matrix(table_1), names nformat(number_d2)

*Notice: all values are weighted average divorce rates (per 1,000 persons per year)

restore

/* Question E */
use "$filepath/pset_4.dta", clear

*Associate number to each US State
encode st, gen(state)
order state, after (st)
drop st

*Identify panel data keeping only observations between 1956 and 1988
xtset state year
keep if year>=1956 &  year<=1988

*Create dummy IMP_UNILATERAL
gen IMP_UNILATERAL = 0
replace IMP_UNILATERAL = 1 if year >= lfdivlaw
label variable IMP_UNILATERAL "State where unilateral divorce laws are already in place"

*Generate state and year dummies
tab year , gen(year_)
local year_fe year_*
tab state , gen(state_)
local state_fe state_*

forval i=1/51{
	bysort state (year): gen timetrend_lin_`i'=_n if state==`i' 
	replace timetrend_lin_`i'=0 if timetrend_lin_`i'==.
	bysort state (year): gen timetrend_sq_`i'=_n^2 if state==`i' 
	replace timetrend_sq_`i'=0 if timetrend_sq_`i'==.
}
local state_timetrend timetrend_lin_*
local state_timetrend_sq timetrend_sq_*
local controls IMP_UNILATERAL `year_fe' `state_fe'

*regression (i)
reg div_rate `controls' [aw = stpop], vce(cluster state)
outreg2 using "$filepath/Table_Question_E.xls", title("Regression Table Question E") keep(IMP_UNILATERAL) label excel replace

*regression (ii) (state-specific linear time trends)
reg div_rate `controls' `state_timetrend' [aw = stpop], vce(cluster state)

outreg2 using "$filepath/Table_Question_E.xls", title("Regression Table Question E") keep(IMP_UNILATERAL) label excel append

*regression (iii) (quadratic state-specific time trends)
reg div_rate `controls' `state_timetrend' `state_timetrend_sq' [aw = stpop], vce(cluster state)

outreg2 using "$filepath/Table_Question_E.xls", title("Regression Table Question E") keep(IMP_UNILATERAL) label excel append

/*
Results:
- In regression (i), which includes only state and year fixed effects (implying a stringent assumption of parallel trends), the coefficient on the treatment indicator is small and statistically insignificant (-0.055). This suggests no clear effect when assuming common time trends across states.
- In regression (ii), where state-specific linear time trends are added, the coefficient becomes positive and statistically significant (0.477). This indicates that after accounting for differential linear trends in divorce rates across states, the introduction of unilateral divorce laws is associated with a significant increase in divorce rates.
- In regression (iii), which includes quadratic state-specific trends, the effect remains positive (0.334) and significant at the 5% level. This supports the robustness of the estimated effect obtained in regression (ii) even when allowing for more flexible, nonlinear state-specific time trends.

Discrepancies among these specifications likely reflect violations of the parallel trend assumption or a misalignment in the polynomial fitting of state-specific time trends. In particular, the shift from an insignificant to a significant estimate (from regression (i) to regressions (ii) and (iii)) suggests that the simple fixed effects model may obscure the true effect due to mis-specification of the underlying trends. This will be investigated in point (k), where we will see that estimating the counterfactual time trends in the outcome variable might be confounded by the dynamic effects of the treatment over time.
 
The three regressions would yield the same results if the parallel trends assumption held perfectly (i.e., if treated and control states had followed the same trajectory in divorce rates in the absence of the reform)
*/

/* Question F */

*Simulation:
preserve 

clear
set obs 6
gen obs = _n
gen state = floor(.9 + obs/3)
bysort state: gen year = _n
gen D = state == 1 & year == 3
replace D = 1 if state == 2 & (year == 2 | year == 3)

gen Y = 0.1 + 0.02 * (year == 2) + 0.05 * (D == 1) + runiform() / 100
gen Y2 = 0.1 + 0.02 * (year == 2) + 0.05 * (D == 1) + 0.3 * (state == 2 & year == 3) + runiform() / 100
gen Y3 = 0.1 + 0.02 * (year == 2) + 0.05 * (D == 1) + 0.4 * (state == 2 & year == 3) + runiform() / 100
gen Y4 = 0.1 + 0.02 * (year == 2) + 0.05 * (D == 1) + 0.5 * (state == 2 & year == 3) + runiform() / 100

*regression (1)
reg Y i.D i.state i.year 
outreg2 using "$filepath/Table_Question_F.xls", title("Regression Table Question F")  label excel replace

*regression (2)
reg Y2 i.D i.state i.year
outreg2 using "$filepath/Table_Question_F.xls", title("Regression Table Question F")  label excel append

*regression (3)
reg Y3 i.D i.state i.year
outreg2 using "$filepath/Table_Question_F.xls", title("Regression Table Question F")  label excel append

*regression (4)
reg Y4 i.D i.state i.year
outreg2 using "$filepath/Table_Question_F.xls", title("Regression Table Question F")  label excel append

/*
We have simulated a setting with a staggered implementation of the treatment with 3 periods and 2 states. In particular, State 1 is treated only in the third period, while State 2 is treated in both the second and third periods. 

4 different outcome variables are estimated. In particular:
- Y reflects a standard DiD setting with parallel trends and a constant treatment effect (ATT) of 0.05.
- Y2, Y3, and Y4 introduce increasing positive trends for State 2 in period 3 (0.3, 0.4, and 0.5 respectively), representing violations of the parallel trends assumption.

All regressions are specified with two-way fixed effects (state and year fixed effects) ("TWFE") and include a dummy D for treatment status.

- In regression (1) (regression on Y), where the treatment effect is constant across states and periods, the coefficient on D is statistically significant and close to the true ATT of 0.05, as expected under the assumption of parallel trends.
- In regressions (2) to (4) (regressions on Y2, Y3, and Y4), however, the coefficient on D becomes increasingly biased downward due to added shocks in state 2, period 3. This occurs because the model wrongly attributes the upward movement in outcomes for treated observations to the treatment, when in fact it is partly driven by an omitted state-specific time trend.

These results illustrate a key issue with using two-way fixed effects in staggered DiD settings: the TWFE estimator implicitly averages over all possible 2×2 comparisons, including comparisons where already-treated units serve as controls. If treatment effects are heterogeneous or if untreated trends differ across states (as in our simulation), these comparisons can receive negative weights and bias the overall estimate.

Therefore, the treatment coefficient can only be estimated consistently in regression (1). In regressions (2)-(4), treatment effect heterogeneity and dynamic treatment timing invalidate the TWFE estimator's interpretation as a causal effect. This illustrates the sensitivity of TWFE DiD estimates to violations of the parallel trends assumption in staggered adoption settings.
*/

/* Question G */

twowayfeweights Y state year D, type(feTR)
twowayfeweights Y2 state year D, type(feTR)
twowayfeweights Y3 state year D, type(feTR)
twowayfeweights Y4 state year D, type(feTR)

restore
/*
In the regression on Y, the treatment effect is homogeneous across groups and time, and the common trends assumption holds. Under these conditions, the two-way fixed effects (TWFE) estimator consistently recovers the ATE, as shown by de Chaisemartin and D'Haultfoeuille (2020). All comparison cells receive positive weights, and the estimate reflects the true underlying effect (≈ 0.05).

However, in Y4, we introduce treatment effect heterogeneity by adding a large shock (+0.5) to State 2 in Period 3 (as discussed in the comment to question (f)). This creates a situation where TWFE estimators break down: they average group-time-specific treatment effects using weights that can be negative, especially when some treated groups serve as controls in certain periods. In fact, the decomposition using "twowayfeweights" confirms that State 2, Year 3 receives a large negative weight (–0.5). Because that group experiences a large positive jump in outcomes, this negative weighting reverses the contribution to the overall DiD estimate, bringing the estimate below zero.

This phenomenon is a known failure in the presence of treatment effect heterogeneity, as formalized by de Chaisemartin and D'Haultfoeuille, who show that TWFE coefficients are weighted sums of group-time-specific ATEs, "with weights that may be negative. Due to the negative weights, the linear regression coefficient may, for instance, be negative while all the ATEs are positive." (2020, p. 2964)
*/

/* Question H */

*create variable init_stpop
gen init_stpop = .
bysort state (year): replace init_stpop = stpop if _n == 1
bysort state (year): replace init_stpop = init_stpop[_n-1] if missing(init_stpop)

*rerun regression i of exercise (e) using init_stpop as weights
reg div_rate i.state i.year IMP_UNILATERAL [aweight = init_stpop], vce(cluster state)
outreg2 using "$filepath/Table_Question_H.xls", title("Regression Table Question H")  label excel replace

*run the Bacon decomposition
bacondecomp div_rate IMP_UNILATERAL [aw=init_stpop]
graph export "$filepath/Plot_H.png", replace

/*Goodman-Bacon (2021) shows that in panel data settings with variation in treatment timing, the standard two-way fixed effects (TWFE) estimator can be decomposed into a weighted average of all possible 2×2 difference-in-differences (DiD) comparisons between different timing groups. These include comparisons of:

- Treated vs never-treated units
- Early-treated vs late-treated units
- Late-treated vs early-treated units
- Always-treated vs timing groups

Each 2×2 comparison receives a weight based on group sizes and the variation in treatment timing. Crucially, if treatment effects are heterogeneous or evolve over time, some timing-only comparisons may receive negative weights, which can bias the TWFE estimate and even flip its sign.

In our decomposition, most of the identifying variation (≈ 88%) comes from comparisons of treated units with never-treated ones. Only about 9% of the variation comes from timing group comparisons (early vs late), and 2.7% from always-treated vs timing comparisons.

Although the output does not display negative weights explicitly, the very small weight on timing-only comparisons suggests that these potentially problematic components play a minor role in driving the estimate. This reduces the concern about bias from negative weighting in our specific case. However, if treatment effects vary over time, even this small component could introduce bias, especially in larger or more unbalanced designs.

Thus, while there is **no direct evidence of negative weights** in our case, Goodman-Bacon's framework helps reveal the relative influence of each component and clarifies the assumptions under which the TWFE estimate can be interpreted causally.*/

/* Question I */

xtset state year

*Creates variable for relative time since union entry
gen relative_divlaw = year - lfdivlaw

*Creates dummy for people who never entered the union
gen never_divlaw = 0
replace never_divlaw = 1 if lfdivlaw > 1988

tab relative_divlaw

*Creates dummies for leads and lags
forvalues k = 10(-1)2 {
gen g_`k' = relative_divlaw == -`k'
}
forvalues k = 0/15 {
gen g`k' = relative_divlaw == `k'
}

reghdfe div_rate g_* g0-g15 [aweight=stpop], absorb(`year_fe' `state_fe') vce(cluster state)
estimates store reg1
outreg2 using "$filepath/Table_Question_I.xls",title("Regression Table Question I")  label excel replace

reghdfe div_rate g_* g0-g15  `state_timetrend' [aweight=stpop], absorb(`year_fe' `state_fe') vce(cluster state)
estimates store reg2
outreg2 using "$filepath/Table_Question_I.xls",title("Regression Table Question I")  label excel append

reghdfe div_rate g_* g0-g15  `state_timetrend' `state_timetrend_sq' [aweight=stpop], absorb(`year_fe' `state_fe') vce(cluster state)
estimates store reg3
outreg2 using "$filepath/Table_Question_I.xls",title("Regression Table Question I")  label excel append 

/*
These event-study regressions estimate the dynamic effects of unilateral divorce law adoption:

(1) The FE-only model shows no significant pre-trends and a sharp increase in divorce rates post-reform,
    with a peak around 5–7 years after, followed by a decline, consistent with Wolfers (2006).

(2) Adding state-specific linear trends increases post-reform effect sizes while preserving the
    absence of pre-trends, reinforcing causal interpretation under relaxed assumptions.

(3) The most flexible model, with quadratic state trends, shows smaller effect sizes and more 
    dissipation over time, suggesting conservative adjustments for long-run dynamics.

These results are generally aligned with what Wolfer (2006) finds, even though we considered a
different subset of observations. In fact, like in Wolfer (2006), our results indicate that 
the divorce rate spiked in the decade following the adoption of unilateral divorce law, 
and this efect declined in the ensuing decade, with fragile evidence of an actually negative effect in the long-term.

Together, these regressions reveal that the reform's effect is not constant: divorce rates
increase temporarily after reform, and then they fade. This is something a model with a single coefficient cannot capture.
*/

/* Question J */

coefplot (reg1, label("FE only")) ///
         (reg2, label("+ Linear trends")) ///
         (reg3, label("+ Quadratic trends")), ///
         keep(g*) vertical yline(0, lpattern(dash)) ///
         xtitle("Years since (until) adoption of unilateral divorce laws") ///
		 xlabel(1 "–10" 3 "–8" 5 "–6" 7 "–4" 9 "–2" ///
           11 "0" 13 "2" 15 "4" 17 "6" ///
           19 "8" 21 "10" 23 "12" 25 "14", grid) ///
         ytitle("Effect on divorce rate") ///
         title("Event Study Graph (1)") ///
         legend(position(2) ring(0) cols(1) region(lcolor(black) lwidth(medium)))

graph export "$filepath/Plot_J.png", replace

/* Question K */
/*Comment: Both authors conduct an analysis of the impact no-fault (i.e. unilateral) divorce laws on rates of divorce. Still, Wolfers is critic toward Friedberg's conclusions and present different results. Let us briefly review their conclusions to understand what and why is different in Wolfers (2006).
Friedberg argues that such laws increased permanently divorce rates, in particular they should account for 1/6 of the rise of divorce rates since the late 1960s. To dwell on the approach, she employed Diff-in-Diff analysis, controlling from state and year fixed effects as well as state-specific time trends.

Wolfers argues that the conclusion from Friedberg are misleading. In particular, he warns diff-in-diff results should be interpreted with caution due to the issue of properly separating preexisting trends from the dynamic effect of a policy change (like no-fault divorces in our case).
His results show that the increase in divorce rates after such laws is just temporary, in particular shortly after their introduction. Indeed, after a decade the effect disappers or even reverses.

Why such different results (Wolfers's arguments presented)? 
First, Wolfers argues that Friedberg's inclusion of state-specific trends might capture the dynamic effects of the policy rather than just preexisting trends, which is a typical issue with Diff-in-Diff as aforementioned.
Second, a problem arises with the "Unilateral" dummy variable by Friedberg's which is originally intended to reflect the entire effect of the law but, instead, as argued by Wolfers reflects the difference between the actual path of divorces and a systematically biased estimate of its counterfactual. Indeed, "including state-specific quadratic time trends might either exacerbate or ameliorate this bias, depending on the specific dynamic response." 
Third, the previous problem is worsen by a reduced number of observations before the policy shock. While Friedberg's sample starts in 1968, Wolfers addressed the issue by taking observation starting in 1956 (thus allowing for a credible identification of preexisting state-specific trends). 
An illustration is provided by Wolfers in the case of California, where Friedberg's model fits a downward sloping trend even though the pre-reform trend is flat or increasing. This mis-specification leads her model to overstate the post-reform increase in divorce rates and falsely suggest a long-term effect.*/

/* Question L */

local state_timetrend timetrend_lin_*
local state_timetrend_sq timetrend_sq_*

* FE only
eventstudyinteract div_rate g_* g0-g15 [aweight=stpop], cohort(lfdivlaw) control_cohort(never_divlaw) absorb(state year) vce(cluster state)
matrix B1 = e(b_iw)
mata st_matrix("SE1", sqrt(diagonal(st_matrix("e(V_iw)"))))
matrix B1 = B1 \ SE1'
matrix list B1

* Linear trends
eventstudyinteract div_rate g_* g0-g15 [aweight=stpop], cohort(lfdivlaw) covariates(`state_timetrend') control_cohort(never_divlaw) absorb(state year) vce(cluster state)
matrix B2 = e(b_iw)
mata st_matrix("SE2", sqrt(diagonal(st_matrix("e(V_iw)"))))
matrix B2 = B2 \ SE2'
matrix list B2

* Quadratic trends
eventstudyinteract div_rate g_* g0-g15 [aweight=stpop], cohort(lfdivlaw) covariates(`state_timetrend' `state_timetrend_sq') control_cohort(never_divlaw) absorb(state year) vce(cluster state)
matrix B3 = e(b_iw)
mata st_matrix("SE3", sqrt(diagonal(st_matrix("e(V_iw)"))))
matrix B3 = B3 \ SE3'
matrix list B3

* Event-study graph
coefplot ///
    (matrix(B1[1]), se(B1[2]) label("FE only")) ///
    (matrix(B2[1]), se(B2[2]) label("+ Linear trends")) ///
    (matrix(B3[1]), se(B3[2]) label("+ Quadratic trends")), ///
    keep(g*) vertical yline(0, lpattern(dash)) ///
    xtitle("Years since (until) adoption of unilateral divorce laws") ///
		 xlabel(1 "–10" 3 "–8" 5 "–6" 7 "–4" 9 "–2" ///
           11 "0" 13 "2" 15 "4" 17 "6" ///
           19 "8" 21 "10" 23 "12" 25 "14", grid) ///
         ytitle("Effect on divorce rate") ///
         title("Event Study Graph (2)") ///
         legend(position(2) ring(0) cols(1) region(lcolor(black) lwidth(medium)))

graph export "$filepath/Plot_L.png", replace

/*
In this question, we estimate the dynamic treatment effects of unilateral divorce laws using the
interaction-weighted estimator from Sun and Abraham (2021). This method corrects the bias that may 
arise in standard TWFE event studies when there is treatment effect heterogeneity and staggered
treatment timing.

We implement this approach under three specifications (just like in (i)):
  - FE only (state and year fixed effects)
  - + Linear state-specific trends
  - + Quadratic state-specific trends

We find that pre-treatment effects (from -10 to -1 years relative to introduction of the unilateral divorce law) 
are flat and close to zero across all specifications, supporting the parallel trends assumption.
Over the very first years of the implementation of the reform, divorce rates increase notably, with effects peaking around years 1–2.
Compared to the TWFE event study in question (i), the Sun & Abraham estimates show
smaller long-run effects. Under the quadratic trend model, post-reform effects decline faster.
This suggests the standard TWFE estimates may have overstated long-run impacts due to
negative weighting and comparisons between early and late treated units.

So, our results based on the method by Sun and Abraham (2021) are consistent with the ones from Wolfers (2006).
However, our results, while confirming a short-run increase in divorce following reform, provide 
evidence of more modest or even fading long-term effects relative to Wolfers (2006).
This is due to the fact that the method by Sun and Abraham (2021) 
produce estimates that are more robust to dynamic treatment effect heterogeneity 
relative to the TWFE framework used by Wolfers (2006).
*/
