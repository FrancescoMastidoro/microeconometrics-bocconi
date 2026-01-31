# Microeconometrics – Problem‑set 2, Exercise 2 (a‑d)                         #
# Group 24
# Group Composition: Van Anh Nguyen, Francesco Mastidoro, Stefano De Bianchi  #


# ───────────────────────────────────────────────────────────────────── #
# 0. Get the username and Define file path conditionally                #
# ───────────────────────────────────────────────────────────────────── #
user <- Sys.info()[["user"]]
message("Running as user: ", user)

# Define base file path per user
if (user == "van") {
  base_dir <- "~/Library/Mobile Documents/com~apple~CloudDocs/Semester 2/Microeconometrics/PSet2/files 2"
} else if (user == "erick") {
  base_dir <- "/home/erick/TEMP/"
} else if (user == "francescomastidoro") {
  base_dir <- "~/Library/Mobile Documents/com~apple~CloudDocs/Bocconi/Corsi - 1 anno/Second semester/Microeconometrics/Problem_Set_II"
} else if (user == "C") {
  base_dir <- "/FILE/PATH/Stefano/"
} else {
  base_dir <- ""  # Default case if user is not listed
}

message("Base directory set to: ", base_dir)


# ───────────────────────────────────────────────────────────────────── #
# 1. Packages & Global Options                                          #
# ───────────────────────────────────────────────────────────────────── #
library(grf)
library(ggplot2)
library(tidyverse)
library(patchwork)

set.seed(123456789)
options(scipen = 8)
on.exit(par(mfrow = c(1, 1)))


# ───────────────────────────────────────────────────────────────────── #
# 2. Load Data                                                          #
# ───────────────────────────────────────────────────────────────────── #
data_file <- file.path(base_dir, "expanded_data.csv")
dat       <- read_csv(data_file, show_col_types = FALSE)


# ───────────────────────────────────────────────────────────────────── #
# 3. Treatment & Sample Construction                                    #
# ───────────────────────────────────────────────────────────────────── #
hy_dat <- dat %>%
  mutate(
    treated = case_when(
      lfdivlaw >= 1969 & lfdivlaw <= 1973 ~ 1,
      lfdivlaw == 2000                   ~ 0,
      TRUE                                ~ NA_real_
    )
  ) %>%
  drop_na(treated) %>%
  group_by(st, county_id) %>%
  mutate(div_rate_diff = div_rate_sim[year == 1978] -
           div_rate_sim[year == 1968]) %>%
  ungroup()

# Filter to baseline (1968) and add covariates
hy_1968 <- hy_dat %>%
  filter(year == 1968) %>%
  mutate(
    urbanization_num = as.integer(urbanization == "Urban"),
    state_id        = as.integer(factor(st))
  )


# ───────────────────────────────────────────────────────────────────── #
# 4. Prepare X, Y, W                                                    #
# ───────────────────────────────────────────────────────────────────── #
Y <- hy_1968$div_rate_diff
W <- hy_1968$treated

drop_cols <- c(
  "div_rate_sim", "div_rate_diff", "treated",
  "year", "lfdivlaw", "st", "county_id", "urbanization"
)

X_raw <- hy_1968 %>% select(-all_of(drop_cols))
X     <- model.matrix(~ . - 1, data = X_raw)


# ───────────────────────────────────────────────────────────────────── #
# 5. OLS Benchmark                                                      #
# ───────────────────────────────────────────────────────────────────── #
ols_df <- bind_cols(
  div_rate_diff = Y,
  treated       = W,
  as_tibble(X)
)

ols <- lm(div_rate_diff ~ treated + ., data = ols_df)
cat("\nOLS coef on treated:\n")
print(coef(summary(ols))["treated", ])


# ───────────────────────────────────────────────────────────────────── #
# 6. Honest Causal Forest & ATE                                         #
# ───────────────────────────────────────────────────────────────────── #
cf_honest <- causal_forest(
  X, Y, W,
  num.trees = 3000,
  clusters  = hy_1968$state_id
)

ate_hon <- average_treatment_effect(
  cf_honest,
  target.sample = "all"
)

cat("\n=== 2(a) Average Treatment Effect ===\n")
cat(
  "ATE (honest forest):",
  round(ate_hon["estimate"], 4),
  "(se:", round(ate_hon["std.err"], 4), ")\n"
)



# EXERCISE 2(a)                                                        

# Comments. We first run an OLS on the 10‑year first‐difference (1978–1968) outcome:  #
#   lm(div_rate_diff ~ treated + all county covariates)                               #
# yields                                                                              #
#   β̂_treated ≈ +0.0156 divorces/1,000  (s.e.0.0776, p=0.84)                    #
# – effectively zero and highly insignificant once we add all X controls.       #
#                                                                               #
# Next, we fit an honest causal forest (3,000 trees, clustered by state) and    #
# estimate the Average Treatment Effect:                                        #
#   ATE ≈ –0.0020 divorces/1,000  (s.e.0.0946)                                  #
#   95% CI ≈ [–0.189, +0.185]                                                   #
#                                                                               #
# Interpretation: both parametric and nonparametric estimates are essentially   #
# zero.  There is no evidence that unilateral divorce laws changed county‐level #
# divorce rates on average.                                                     #
#                                                                               #
# Comparison to Exercise 1(c): the simple DID gave +1.7007 (s.e.0.27).  Here,   #
# with rich controls and flexible heterogeneity, that large positive effect     #
# vanishes, implying the earlier OLS/DiD estimate was driven by misspecification#
# or confounding rather than a true causal impact.                              #
# ------------------------------------------------------------------------------#


# ───────────────────────────────────────────────────────────────────── #
# 7. Heterogeneity Diagnostics                                          #
# ───────────────────────────────────────────────────────────────────── #

## 7.1 Calibration Test
cat("\n=== 2(b)(i) Calibration Test ===\n")
print(test_calibration(cf_honest))

## 7.2 Variable Importance Plot
vi <- tibble(
  Variable   = colnames(X),
  Importance = variable_importance(cf_honest)
)

ggplot(vi, aes(x = reorder(Variable, Importance), y = Importance)) +
  geom_point(size = 2) +
  coord_flip() +
  labs(
    title = "Causal Forest – Variable Importance",
    x     = NULL,
    y     = "GRF Importance"
  ) +
  theme_minimal()


## 7.3 Best‑Linear Projection (BLP)
regressors <- c(
  "education_rate", "childcare_availability", "unemployment_rate",
  "median_income", "urbanization_num", "marriage_rate",
  "religious_adherence", "alcohol_consumption",
  "domestic_violence_rate", "women_labor_force_participation",
  "housing_cost", "crime_rate", "social_services_spending"
)

present <- intersect(regressors, colnames(X))
blp_mat <- best_linear_projection(
  cf_honest,
  X[, present, drop = FALSE]
)

blp_df <- data.frame(
  Variable   = rownames(blp_mat),                     # row names
  Estimate   = blp_mat[ , "Estimate"     ],           # numeric vectors
  Std_Error  = blp_mat[ , "Std. Error"   ],
  p_value    = blp_mat[ , grep("^Pr", colnames(blp_mat)) ]   # the p‑value col
)

# drop the intercept
blp_df <- blp_df[ blp_df$Variable != "(Intercept)", ]

# round numeric columns
blp_df[ , sapply(blp_df, is.numeric) ] <-
  lapply(blp_df[ , sapply(blp_df, is.numeric) ], round, 4)

print(blp_df)
ggplot(blp_df, aes(x = Variable, y = Estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = Estimate - 1.96*Std_Error, ymax = Estimate + 1.96*Std_Error), width = 0.2) +
  coord_flip() +
  labs(title = "Best Linear Projection of Treatment Effect Heterogeneity",
       x = "Covariate",
       y = "Effect Modification") +
  theme_minimal()


## 7.4 CATE Distribution
preds <- predict(cf_honest)$predictions
hist(
  preds,
  breaks = 30,
  main   = "Distribution of Predicted CATEs",
  xlab   = "CATE (Δ divorces per 1k)",
  col    = "lightblue"
)


## 7.5 Decile Table & t‑test
deciles <- cut(
  preds,
  breaks = quantile(preds, probs = seq(0, 1, 0.1)),
  include.lowest = TRUE,
  labels = paste0("D", 1:10)
)

dec_stats <- tibble(Decile = deciles, CATE = preds) %>%
  group_by(Decile) %>%
  summarise(
    Mean = mean(CATE),
    SD   = sd(CATE),
    N    = n(),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))

print(dec_stats)


## 7.6 Targeting‑Operator Characteristic (TOC)
n     <- nrow(X)
train <- sample(seq_len(n), n / 2)

cf_tr <- causal_forest(X[train, ], Y[train], W[train])
cf_ev <- causal_forest(X[-train, ], Y[-train], W[-train])

toc   <- rank_average_treatment_effect(
  cf_ev,
  predict(cf_tr, X[-train, ])$predictions
)

plot(
  toc,
  main = "Targeting‑Operator Characteristic",
  xlab = "Share of Population Targeted (q)",
  ylab = "ATE among Targeted – Overall ATE"
)

# 2(b)(i) Calibration & BLP
# We first run test_calibration: the coefficient on differential.forest.prediction is 1.3339 (p<0.001), so the forest’s CATE estimates are well calibrated and pick up real heterogeneity beyond the mean effect.
# Variable‐importance (GRF) ranks religious_adherence, crime_rate, women_labor_force_participation, urbanization_num and domestic_violence_rate as the top drivers of heterogeneity.
# The Best Linear Projection regresses the estimated CATEs on covariates: higher urbanization raises the local effect by +0.321 (p=0.050), while higher religious adherence lowers it by –0.0177 (p<0.001); domestic_violence_rate and women_labor_force_participation enter with marginal significance (p≈0.06 and 0.097).

# 2(b)(ii) Targeting‐Operator Characteristic (TOC)
# We split the sample, train on one half, predict on the other, and plot ATE(q) – ATE(all) against q (share targeted).
# The curve lies well above zero for small q (peaking ~0.5–0.6 at q≈0.1) and declines to zero at q=1: targeting the top 10% most‐responsive units would yield an effect of ~0.5 divorces/1,000 above the overall ATE, confirming useful treatment targeting.

# 2(b)(iii) CATE distribution & deciles
# The histogram of predicted CATEs shows wide dispersion (≈–0.5 to +1.0 divorces/1,000).
# Decile means range from –0.31 (lowest decile) to +0.42 (highest), so some counties see negative effects while others see substantial positive effects.
# To illustrate drivers, one can plot predicted CATEs against top covariates (e.g. religious_adherence, urbanization_num) and observe monotonic relationships.

# 2(c) Evidence of heterogeneity
# Yes: the significant calibration test, non‐zero BLP coefficients on key covariates, and a broad CATE distribution all point to meaningful treatment effect heterogeneity.
# In particular, urban (high urbanization_num) and low‐religiosity counties experience stronger increases in divorce rates, whereas highly religious or rural counties show little or negative effects.

# ───────────────────────────────────────────────────────────────────── #
# 8. Honest vs. Non‑Honest Trees                                        #
# ───────────────────────────────────────────────────────────────────── #
cf_nohonest <- causal_forest(
  X, Y, W,
  num.trees = 3000,
  clusters  = hy_1968$state_id,
  honesty   = FALSE
)

ate_nohon <- average_treatment_effect(
  cf_nohonest,
  target.sample = "all"
)

cat("\n=== 2(d) Honest vs. Non‑Honest ATE Comparison ===\n")
cat("Honest ATE:    ", round(ate_hon["estimate"], 4),
    " (se =", round(ate_hon["std.err"], 4), ")\n")
cat("Non‑Honest ATE:", round(ate_nohon["estimate"], 4),
    " (se =", round(ate_nohon["std.err"], 4), ")\n")

# 2(d) Honest vs. non‑honest trees

# Honest trees: each tree randomly splits its in‑bag sample into two halves—
# one “splitting” sample used to choose split points 
# and one “estimation” sample used to estimate leaf‑specific treatment effects.  
# This separation avoids the bias that arises from using the same data to both find splits
# and to fit effects, yielding unbiased CATE estimates and valid standard errors.

# Comparison:
# Honest ATE      = –0.0020  (se = 0.0946)
# Non‑honest ATE  = –0.0189  (se = 0.0954)
# ⇒ virtually identical average effects in our sample.

# When would we expect a difference between the Honest and the Non-honest ATE?
# In small samples or with very many/fine splits, non‑honest trees can overfit—
# using the same observations to pick splits and estimate effects tends to
# bias both CATE and ATE estimates (and underestimate SEs).
# Honesty is most crucial when tree complexity is high relative to sample size,
# or when treatment effect heterogeneity is strong but data are noisy.
