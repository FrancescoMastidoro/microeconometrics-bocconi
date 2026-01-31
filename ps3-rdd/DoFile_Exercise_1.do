/* Group number:24 */
/* Group composition: Stefano De Bianchi, Francesco Mastidoro, Van Anh Nguyen  */

local user = c(username)
display "`user'"

if ("`user'" == "erick") {
    global filepath "/home/erick/TEMP/"
}

if ("`user'" == "francescomastidoro") {
    global filepath "/Users/francescomastidoro/Library/Mobile Documents/com~apple~CloudDocs/Bocconi/Corsi - 1 anno/Second semester/Microeconometrics/Problem_Set_III/Output"
}

if ("`user'" == "stefa") {
    global filepath "C:\Users\stefa\Desktop\stata_files"
}


cap which rdrobust
if _rc {
    ssc install rdrobust
}

cap which rddensity
if _rc {
    ssc install rddensity
}

cap which lpdensity
if _rc {
    ssc install lpdensity
}

/* Exercise 1 */

use "$filepath/pset_3.dta", clear

/* Question A */

* RD Plot
rdplot T X, ///
    graph_options( ///
		ytitle("Treatment Variable") ///
		xtitle("Running Variable") ///
		title("RD Plot of Islamic Mayor on Islamic Vote Margin") ///
		legend(off))

graph export "$filepath/pset_3_exercise_1_question_1_a.png", replace

/* This RD design is a SHARP RD, since the treatment variable (Islamic mayor in 1994) changes deterministically at the cutoff:
a municipality receives treatment (islam_mayor = 1) if and only if the Islamic vote margin > 0.
There is no partial compliance or probabilistic assignment around the threshold.*/

/* Question B */

local covariates hischshr1520m i89 vshr_islam1994 partycount lpop1994 merkezi merkezp subbuyuk buyuk
local num : list sizeof covariates

matrix balance = J(`num', 3, .)

local intervals

* Loop over covariates
local row = 1
foreach z in `covariates' {
    quietly rdrobust `z' X, kernel(triangular) p(1) bwselect(mserd)

    matrix balance[`row',1] = round(e(tau_cl), .001)
    matrix balance[`row',2] = round(e(pv_cl), .001)
    matrix balance[`row',3] = round(e(N_h_l) + e(N_h_r), .001)

    local h_l = round(-e(h_l), .001)
    local h_r = round(e(h_r), .001)
    local interval = "[`h_l', `h_r']"
    local intervals `"`intervals' "`interval'" "'
    
    local ++row
}

* Row labels
local rownames
foreach var in `covariates' {
    local lbl : variable label `var'
    if "`lbl'" == "" local lbl "`var'"

    * Clean label
    local lbl : subinstr local lbl " " "_", all
    local lbl : subinstr local lbl "-" "_", all
    local lbl : subinstr local lbl `"""' "", all
    local lbl = substr("`lbl'", 1, 32)
    local rownames `"`rownames' `lbl'"'
}

matrix rownames balance = `rownames'
matrix colnames balance = ///
    "RD Estimator" ///
    "p-value" ///
    "Effective N"

putexcel set "$filepath/Table_1.xlsx", replace

* Column headers
putexcel A1 = ("Label") B1 = ("MSE-Optimal Bandwidth") ///
          C1 = ("RD Estimator") D1 = ("p-value") E1 = ("Effective Number of Observations")

* Write string intervals and row labels
local i = 2
foreach lbl of local rownames {
    putexcel A`i' = ("`lbl'")
    local i = `i' + 1
}

local i = 2
foreach iv of local intervals {
    putexcel B`i' = ("`iv'")
    local i = `i' + 1
}

putexcel C2 = matrix(balance), nformat(number_d3)

putexcel (A1:E1), bold border(bottom thick)
putexcel (A2:A10), bold border(right thick)

/* Question C */

foreach z in `covariates' {
    rdplot `z' X , kernel(triangular) p(1) graph_options(title(`z' vs. Islamic Vote Margin) legend(off) name(`z'_X, replace) nodraw) replace
	
}

graph combine hischshr1520m_X i89_X vshr_islam1994_X partycount_X lpop1994_X merkezi_X merkezp_X subbuyuk_X buyuk_X, xcommon iscale(.5)
graph export "$filepath/Graph_1.png", replace

/* Question D */

rdrobust Y X, kernel(triangular) p(1) bwselect(mserd)

scalar h_left = -e(h_l)
scalar h_right = e(h_r)

* Histogram
twoway ///
    (histogram X if X >= h_left & X < 0, freq width(1) color(navy)) ///
    (histogram X if X >= 0 & X <= h_right, freq width(1) color(orange) xline(0, lcolor(gs8) lwidth(medthick) lpattern(dash))), ///
    name(hist_1, replace) ///
    graphregion(color(white)) ///
    xlabel(-30(10)30) nodraw ///
    xtitle(Score) ///
    ytitle(Number of Observations) ///
    legend(off)

local h_l = h_left
local h_r = h_right

* Density of running variable (X)
rddensity X, plot ///
    plot_range(`h_l' `h_r') ///
    graph_opt(name(dens_1, replace) nodraw legend(off) xline(0, lcolor(gs8) lwidth(medthick) lpattern(dash)) xtitle(Score) ytitle(Density))

* Combine the two plots
graph combine hist_1 dens_1, rows(1) ///
	title("Distribution and Density of Running Variable (X)") ///
	subtitle("Cutoff at 0, colored by side of threshold")
graph export "$filepath/Graph_2.png", replace

/* Question E */
rddensity X, all plot ///
    graph_opt( ///
        title("Test for Manipulation of Running Variable") ///
        subtitle("Density of Islamic Vote Margin at Cutoff") ///
        xtitle("Islamic Vote Margin (X)") ///
        ytitle("Density") ///
        graphregion(color(white)) ///
        legend(off) ///
        name(density_X, replace) ///
    )

graph export "$filepath/pset_3_exercise_1_question_1_e.png", replace

/* 
We use the "rddensity" command to test for potential manipulation of the running variable (X: Islamic vote margin) at the threshold value of 0. 
This is a crucial diagnostic test in regression discontinuity designs, as continuity in the distribution of the running variable at the cutoff is a key identifying assumption.

The null hypothesis (H0) is that the density of X is continuous at the cutoff (i.e., no sorting or manipulation). A rejection of H0 would suggest that municipalities may have been able to manipulate the vote margin around the threshold, thus invalidating the RDD.

The results are as follows:
- Robust inference yields a test statistic of T = -1.394 with a p-value of 0.163. We fail to reject the null hypothesis at conventional significance levels, suggesting no evidence of manipulation.
- Conventional inference, however, produces a significant test statistic (T = -2.445, p = 0.015), indicating a possible discontinuity.

Given the higher credibility of robust inference in this context, we place more weight on the robust p-value. 
Moreover, visual inspection of the density plot shows no apparent jump at the cutoff, with overlapping confidence intervals on both sides.

Overall, we find no strong evidence of manipulation at the cutoff. These findings support the validity of the RDD design for subsequent causal analysis.
*/

/* Question F */

* 1. Baseline placebo RD tests at alternative cutoffs

local placebo_cutoffs -10 -5 5 10

foreach c of local placebo_cutoffs {
    display "=== Baseline RD Test at cutoff = `c' ==="
    rdrobust Y X, kernel(triangular) p(1) bwselect(mserd) c(`c')
}

* Cutoff = -10:
* Conventional p-value: 0.003
* Robust p-value:       0.006

* Cutoff = -5:
* Conventional p-value: 0.246
* Robust p-value:       0.268

* Cutoff = 5:
* Conventional p-value: 0.624
* Robust p-value:       0.472

* Cutoff = 10:
* Conventional p-value: 0.193
* Robust p-value:       0.162

* 2. Robust placebo tests to eliminate contamination from treatment

* Restrict to untreated units (T = 0)
preserve
drop if T == 1
foreach c in -10 -5 {
    display "=== Robust RD Test (T = 0 only) at cutoff = `c' ==="
    rdrobust Y X, kernel(triangular) p(1) bwselect(mserd) c(`c')
}
restore

* Cutoff = -10:
* Conventional p-value: 0.157
* Robust p-value:       0.295

* Cutoff = -5:
* Conventional p-value: 0.300
* Robust p-value:       0.495

* Restrict to treated units (T = 1)
preserve
drop if T == 0
foreach c in 5 10 {
    display "=== Robust RD Test (T = 1 only) at cutoff = `c' ==="
    rdrobust Y X, kernel(triangular) p(1) bwselect(mserd) c(`c')
}
restore

* Cutoff = 5:
* Conventional p-value: 0.447
* Robust p-value:       0.462

* Cutoff = 10:
* Conventional p-value: 0.301
* Robust p-value:       0.416

/*
We conduct placebo tests by estimating RD effects at alternative thresholds (-10, -5, 5, and 10) to detect potential discontinuities in the outcome variable away from the true cutoff.

In the baseline analysis, we find that conventional and robust p-values are well above conventional significance levels at the -5, 5, and 10 cutoffs, indicating no evidence of spurious discontinuities. Instead, we find a significant discontinuity at the -10 cutoff (conventional p-value = 0.003; robust p-value = 0.006), which could signal a violation of the RD assumption.

To investigate this further, we rerun the analysis restricting the sample to untreated municipalities (T = 0). The effect at -10 becomes statistically insignificant (robust p = 0.295), suggesting that the initial rejection may have been due to treatment spillover.

We apply the same logic to the other placebo cutoffs, confirming that estimates remain insignificant under these robustness checks.

These findings support the validity of the RD design: we find no robust evidence of discontinuities in the outcome variable away from the true cutoff.
*/

/* Question G */

quietly rdrobust Y X, c(0) kernel(triangular) p(1) bwselect(mserd)

rdplot Y X if -e(h_l) <= X & X <= e(h_r), h(`e(h_l)' `e(h_r)') nbins(40) kernel(triangular) p(1) ///
    graph_options( ///
        legend(off) ///
        title("RD Plot: Islamic Vote Margin and Share of Educated Women (15–20)") ///
        ytitle("Outcome") ///
        xtitle("Running Variable") ///
        graphregion(color(white)) ///
    )

graph export "$filepath/pset_3_exercise_1_question_1_g.png", replace

/* 
This RD plot visualizes the relationship between the outcome variable (Y: share of women aged 15–20 with high school education)
and the running variable (X: Islamic vote margin in 1994), using 40 evenly spaced bins within the optimal bandwidth.

The vertical dashed line at 0 marks the cutoff that determines treatment assignment (i.e., whether a municipality elected an Islamic mayor).
There appears to be a downward jump in the outcome at the threshold, suggesting a potential negative discontinuity.

This visual evidence indicates that municipalities narrowly won by Islamic parties may have experienced a reduction 
in female educational attainment among young women, relative to those narrowly lost by them.

This pattern is explored more formally in the following question using the RD estimator.
*/

/* Question H */

* RD estimation using a linear polynomial and uniform kernel
rdrobust Y X, p(1) kernel(uni) bwselect(mserd)
* Coefficient: 3.2019 
* Conventional p-value: 0.018
* Robust p-value:       0.041

* RD estimation using a linear polynomial and triangular kernel
rdrobust Y X, p(1) kernel(tri) bwselect(mserd)
* Coefficient: 3.0195 
* Conventional p-value: 0.034
* Robust p-value:       0.076

* Save bandwidths for later use (k)
ereturn list
scalar opt_i = e(h_l)
scalar h_r = e(h_r)

/*
We estimate the causal effect of electing an Islamic mayor on the share of women aged 15–20 
with high school education, using a local linear regression (p = 1) in an RD framework. 

Using a uniform kernel, we find an estimated effect of 3.20 percentage points, 
which is statistically significant at the 5% level under both conventional (p = 0.018) 
and robust (p = 0.041) inference.

With a triangular kernel, the estimated effect is slightly smaller: 3.02 percentage points, 
statistically significant at the 5% level with conventional inference (p = 0.034) 
but only at the 10% level using robust standard errors (p = 0.076).

The magnitude of the estimates is thus consistent across kernels (less than 6% difference), 
and statistical significance is preserved at the 10% level in all cases. 
This indicates that the results are robust to kernel choice.

Substantively, this suggests that Islamic mayors had a positive and economically meaningful effect
on the educational attainment of young women in the municipalities they governed.
*/

/* Question I */

* 1. Create polynomial terms of the running variable X (Islamic vote margin)
gen X2 = X^2
gen X3 = X^3
gen X4 = X^4

* 2. Interactions of treatment with polynomials
gen TX1 = T*X
gen TX2 = T*X2
gen TX3 = T*X3
gen TX4 = T*X4

* 3. Construct triangular kernel weights for global fit
sum X, detail
scalar xmin = r(min)
scalar xmax = r(max)

gen weight_tri_i = .
replace weight_tri_i = 1 - abs(X/xmin) if X < 0
replace weight_tri_i = 1 - abs(X/xmax) if X >= 0

* 4. Global polynomial regression without kernel weights
reg Y T X X2 X3 X4 TX1 TX2 TX3 TX4
* Coefficient on T: 3.6829 ; p-value: 0.024

* 5. Global polynomial regression with triangular kernel weights
reg Y T X X2 X3 X4 TX1 TX2 TX3 TX4 [aw = weight_tri_i]
* Coefficient on T: 3.0284 ; p-value: 0.043

/* Question J */

* 1. Obtain optimal bandwidths from rdrobust and store as locals
rdrobust Y X, kernel(triangular) p(1) bwselect(mserd)

local opt_i = e(h_l)
local h_l = `opt_i'
local h_r = e(h_r)

display "`opt_i'"

* 2. Local linear regressions without kernel weights
reg Y X if X < 0 & X >= -`opt_i'
matrix coef_l = e(b)
scalar intercept_l = coef_l[1, 2]

reg Y X if X >= 0 & X <= `opt_i'
matrix coef_r = e(b)
scalar intercept_r = coef_r[1, 2]

scalar diff_unweighted = intercept_r - intercept_l
scalar list diff_unweighted
* Treatment effect without weights: ~3.06

* 3. Generate triangular kernel weights within optimal bandwidth window
gen weight_tri_j = .
replace weight_tri_j = 1 - abs(X / `opt_i') if X < 0 & X >= -`opt_i'
replace weight_tri_j = 1 - abs(X / `opt_i') if X >= 0 & X <= `opt_i'

* 4. Weighted regressions using triangular kernel weights
reg Y X [aw = weight_tri_j] if X < 0 & X >= -`opt_i'
matrix coef_lw = e(b)
scalar intercept_lw = coef_lw[1, 2]

reg Y X [aw = weight_tri_j] if X >= 0 & X <= `opt_i'
matrix coef_rw = e(b)
scalar intercept_rw = coef_rw[1, 2]

scalar diff_weighted = intercept_rw - intercept_lw
scalar list diff_weighted
* Treatment effect with weights: ~3.02 (matches rdrobust)

* 5. rdrobust result for comparison
rdrobust Y X, kernel(triangular) p(1) bwselect(mserd)

/*
When we estimate the local linear regressions on either side of the cutoff without kernel weights, 
the estimated treatment effect (the difference between the two intercepts) is about 3.06, 
which differs from the the estimate reported in (h) using the triangular kernel (3.0195).

To replicate rdrobust estimates under triangular kernels, we run manually weighted regressions using 
triangular kernel weights (as done by "rdrobust"). When doing this, 
the point estimate of the RD treatment effect becomes 3.0195, which exactly matches the point estimate from "rdrobust" in (h). 
This confirms the correctness of our manual implementation of the local linear RD estimator with kernel weights.

Neverthless, in this replication, standard errors and p-values are not identical because `rdrobust` applies a more sophisticated variance 
estimation procedure (nearest-neighbor variance) and bias correction. In contrast, item (j) uses simple weighted 
OLS regressions without bias correction or robust standard errors. 
Thus, while the point estimate is the same, the full rdrobust output (e.g., robust SEs, CI bounds) cannot 
be perfectly replicated without also replicating its inferential procedures.


Relative to the global approach in (i), the local approach avoids extrapolation and 
places higher emphasis on observations near the cutoff, making it more credible.

In particular, the global approach in (i) fits a 4th-order polynomial using the full sample, 
which may lead to overfitting and implausible curvature in regions far from the cutoff. 
This can introduce bias, especially if the functional form is misspecified. Additionally, 
the global regression places equal weight on all observations regardless of their distance from the threshold, 
violating the RD principle of local identification.

In contrast, the local approach in (j) focuses exclusively on observations within an optimal bandwidth 
around the cutoff and assigns more weight to units close to the threshold (via kernel weighting). 
This reduces bias and improves the credibility of the causal interpretation by emphasizing comparisons 
between treated and control units that are most similar in terms of the running variable.
*/

/* Question K */

local mult_list 0.5 0.75 1 1.25 1.5

matrix results = J(5, 4, .)
local i = 1
foreach m of local mult_list {
    scalar bw = `m' * opt_i
    rdrobust Y X, h(`=bw') kernel(triangular) p(1)
    matrix results[`i',1] = `m'
    matrix results[`i',2] = e(tau_cl)
    matrix results[`i',3] = e(ci_l_cl)
    matrix results[`i',4] = e(ci_r_cl)
	
    local bwidth : display %5.2f bw
    local lbl`i' = "`m'*opt_i = `bwidth'"
	
    local ++i
}
matrix colnames results = "Multiplier" "Estimate" "CI_lower" "CI_upper"

preserve
clear
set obs 5

gen x = _n
gen estimate = .
gen cil = .
gen ciu = .

forval i = 1/5 {
    replace estimate = results[`i',2] in `i'
    replace cil = results[`i',3] in `i'
    replace ciu = results[`i',4] in `i'
}

label define bwlbl 1 "`lbl1'" ///
                  2 "`lbl2'" ///
                  3 "`lbl3'" ///
                  4 "`lbl4'" ///
                  5 "`lbl5'"
label values x bwlbl

twoway ///
    (rcap ciu cil x, lcolor(navy) lwidth(medium)) ///
    (scatter estimate x, mcolor(cranberry) msymbol(circle) msize(medium)), ///
    xlabel(1 2 3 4 5, valuelabel labsize(small) angle(30)) ///
    yline(0, lpattern(dash) lcolor(black)) ///
    xtitle("Bandwidth Used") ///
    ytitle("RD Treatment Effect") ///
    title("RD Estimates at Varying Bandwidths") ///
    graphregion(color(white)) ///
    legend(off) ///
    ylabel(, grid)

graph export "$filepath/Graph_3.png", replace
restore

/*
In this question, we assess the robustness of our RD treatment effect estimate with respect to bandwidth choice. 
Using the optimal MSE bandwidth (opt_i ≈ 17.24) as a baseline, we re-estimate the treatment effect at five different bandwidths: 0.5×opt_i, 0.75×opt_i, opt_i, 1.25×opt_i, and 1.5×opt_i.

The resulting estimates, plotted in Graph 3, remain consistently around 2.7–2.9 percentage points, with overlapping 
confidence intervals across all bandwidths. This indicates that our main RD estimate is stable and statistically 
robust to moderate changes in bandwidth selection, supporting the credibility and reliability of our causal inference.

However, statistical significance is only achieved when the bandwidth exceeds approximately 17.24 (the optimal bandwidth). This reflects the fact that increasing the bandwidth increases the number of observations used in estimation, thereby reducing the variance and tightening the confidence intervals. In other words, while larger bandwidths may introduce some bias, they also reduce standard errors, allowing for clearer identification of the treatment effect.
*/
