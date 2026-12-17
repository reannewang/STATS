## Is previous injuries a better predictor of current injuries than training load?

library(tidyverse)
library(lme4)      


players <- read_csv("league_players.csv", show_col_types = FALSE) %>%
  mutate(
    team = factor(team),
    position = factor(position, levels = c("GK", "DEF", "MID", "FWD")),
    training_load_fac = factor(training_load),
    # Categorical groupings for contingency table & collapsibility checks 
    injured_fac = factor(injured, levels = c(0, 1), labels = c("No", "Yes")),
    prev_inj_grp = factor(ifelse(prev_injuries == 0, "0",
                                 ifelse(prev_injuries == 1, "1", "2+")),
                          levels = c("0", "1", "2+")),
    load_grp = factor(ifelse(training_load <= 2, "Low (1-2)",
                             ifelse(training_load == 3, "Med (3)", "High (4-5)")),
                      levels = c("Low (1-2)", "Med (3)", "High (4-5)"))
  )


# 1. CONTINGENCY TABLES & COLLAPSIBILITY 
# Check marginal vs conditional associations between prev_injuries,
# training_load, and injured before fitting regression models

# 1.1 Two-way contingency tables & Pearson chi-squared tests 
tab_prev <- table(players$prev_inj_grp, players$injured_fac)
tab_load <- table(players$load_grp, players$injured_fac)
tab_pred <- table(players$prev_inj_grp, players$load_grp)

prop.table(tab_prev, margin = 1)  # Row proportions of injury by previous injuries
# injury rate triples from 0 to 2+ previous injuries

prop.table(tab_load, margin = 1)  # Row proportions of injury by training load
# injury rate doubles from low to high training load

chisq.test(tab_prev)           # Test independence: prev_injuries vs injured
# X^2= 31.392, df= 2, p= 1.525e-07
chisq.test(tab_prev)$expected  # Verify expected cell counts >= 5
# min expected 28.56 >= 5
chisq.test(tab_load)           # Test independence: training_load vs injured
# X^2= 13.876, df= 2, p= 0.0009702
chisq.test(tab_pred)           # Check if the two predictors are independent
#X^2= 2.3893, df= 4, p= 0.6646

# very low p values provide strong evidence against independence for "previous injuries vs injured" and "training loads vs injured"
# prev_injuries X^2 is much larger than training_load X^2 at same df
# two predictors are independent of each other 

# 1.2 Three-way log-linear model for conditional independence 

# Models cell counts n_ijk ~ Poisson(mu_ijk) across (prev_inj_grp, load_grp, injured_fac)
tab_3way <- as.data.frame(table(
  PrevInj = players$prev_inj_grp,
  Load    = players$load_grp,
  Injured = players$injured_fac
))

# Fit saturated 3-way log-linear model 
ll_sat <- glm(Freq ~ PrevInj * Load * Injured, family = poisson, data = tab_3way)
drop1(ll_sat, test = "Chisq")  # Test if 3-way interaction is needed
# LRT= 6.8101, df= 4, p= 0.1463 > 0.05
# AIC decreases from 126.11 to 124.92
# no statistically significant evidence of a three-way interaction
# effect of previous injuries on injuries is consistent across training loads

# All 2-way interactions model 
ll_2way <- glm(Freq ~ (PrevInj + Load + Injured)^2, family = poisson, data = tab_3way)
drop1(ll_2way, test = "Chisq") # Test conditional independence of each pair given the 3rd
# PrevInj:Load 
#            LRT= 0.9852, df= 4, p= 0.912038, AIC decreases (124.92 to 117.9)
#           previous injuries and training load conditionally independent given injured

# PrevInj:Injured
#           LRT= 28.9291, df= 2, p= 5.496e-07, AIC increases (124.92 to 149.74)
#           strong conditional association given training load

# Load:Injured
#           LRT= 12.3593, df= 2, p= 0.002071, AIC increases (124.92 to 133.28)
#           statistically significant condition association given previous injuries,
#           much smaller LRT compared to previous injuries and injured at same df.

# PrevInj:Load can be dropped, PrevInj:Injured and Load:Injured are significant.


# 2. LOGISTIC REGRESSION & MODEL SELECTION 
# Compare explanatory power of prev_injuries vs training_load individually and jointly

# 2.1 Single-predictor models vs Null model

m_null <- glm(injured ~ 1, family = binomial(link = "logit"), data = players)
m_prev <- glm(injured ~ prev_injuries, family = binomial(link = "logit"), data = players)
m_load <- glm(injured ~ training_load, family = binomial(link = "logit"), data = players)

# Compare deviance reduction from null model and AIC across single-predictor models
anova(m_null, m_prev, test = "Chisq")  # LRT for prev_injuries alone
#Resid. Dev drops by (594.71-562.71)= 32 and loses 1 df, p= 1.542e-08

anova(m_null, m_load, test = "Chisq")  # LRT for training_load alone
AIC(m_null, m_prev, m_load)
# Resid. Dev drops by (594.71-583.27)= 11.44 and loses 1 df, p= 0.000717

# Previous injuries reduces residual deviance by almost 3x more than for training load with same df.

# 2.2 Joint additive model & functional form check 
m_both <- glm(injured ~ prev_injuries + training_load,
              family = binomial(link = "logit"), data = players)

# Check if training_load acts linearly or requires factor dummy variables
m_both_fac <- glm(injured ~ prev_injuries + training_load_fac,
                  family = binomial(link = "logit"), data = players)
anova(m_both, m_both_fac, test = "Chisq")  # LRT: linear vs categorical training_load
# Resid. Dev drops by only 3.27 on 3 df, (p= 0.3521 > 0.05)
# linear log-odds term for training load is adequate

# Check interaction between prev_injuries and training_load
m_both_int <- glm(injured ~ prev_injuries * training_load,
                  family = binomial(link = "logit"), data = players)
anova(m_both, m_both_int, test = "Chisq")
# adding prev_injuries:training_load reduces Resid. Dev by only 2.48 on 1 df, (p= 0.1153 > 0.05)
# no evidence of an interaction is needed, m_both is preferred

# Single-term deletions from joint model
drop1(m_both, test = "Chisq") 
# dropping prev_injuries: Deviance increases by (583.27-552.80)= 30.47 on 1 df
# p= 3.397e-08, AIC increases by (587.27-558.80)= 28.47

# dropping training_load: Deviance increases by (562.71-552.80)= 9.91 on 1 df
# p= 0.001643, AIC increases by (566.71-558.80)= 7.91

# prev_injuries is a stronger predictor in this model because of its greater increase in both deviance and AIC
# when dropped, compared to dropping training_load.


# 2.3 Controlling for confounding covariates (age, minutes_played, bmi, position)
m_full <- glm(injured ~ prev_injuries + training_load + age + minutes_played +
                bmi + position,
              family = binomial(link = "logit"), data = players)
summary(m_full)

# Drop non-significant covariates 
drop1(m_full, test = "Chisq")

# Non-significant: minutes_played (LRT= 0.0020, p= 0.964), 
#                 bmi            (LRT= 0.3044,  p= 0.5812),
#                 position       (LRT= 2.3221,  p= 0.5083)
# All improve AIC, don't add statistically significant explanatory value 
# Drop: minutes_played, bmi, and position 

# Significant: prev_injuries (LRT= 30.8619, p= 2.771e-08),
#              training_load (LRT= 6.9742,  p= 0.0082691),
#              age           (LRT= 13.7495, p= 0.0002089).

# All significantly affect injury odds with p < 0.01
# Dropping prev_injuries causes the greatest increase in deviance of all
# Keep: prev_injuries, training_load, and age

# Parsimonious final GLM retaining significant predictors (prev_injuries, training_load, age)
m_final <- glm(injured ~ prev_injuries + training_load + age,
               family = binomial(link = "logit"), data = players)

# Verify via LRT that dropping minutes_played, bmi, and position does not worsen fit
anova(m_final, m_full, test = "Chisq")  
# Resid. Dev increases by only 3.05 on 5 df, (p= 0.6929) 
# dropping minutes_played, bmi, and position does not worsen fit
# keep m_final

summary(m_final)
drop1(m_final, test = "Chisq") #Compare LRT of prev_injuries vs training_load
AIC(m_null, m_prev, m_load, m_both, m_final, m_full)
# m_final has lowest AIC= 547.27 of all models, all significant:
#         prev_injuries (z = 5.61, LRT = 31.48, p = 2.01e-08; AIC +29.48 if dropped),
#         training_load (z = 2.90, LRT = 8.59, p = 0.00338; AIC +6.59 if dropped), 
#         age (z = 3.62, LRT = 13.53, p = 0.000234) 
# prev_injuries LRT is over 3 times greater than training_load LRT, both on 1 df, confirming it as the stronger predictor.


# 3: EFFECT SIZES, ODDS RATIOS & CONTRASTS

# 3.1 Per-unit Odds Ratios and 95% Profile Likelihood CIs 
exp(cbind(OR = coef(m_final), confint(m_final)))

# prev_injuries: OR = 1.67 (95% CI: 1.40, 2.00) -> +66.7% injury odds per prior injury, holding training_load and age constant.
# training_load: OR = 1.38 (95% CI: 1.11, 1.71) -> +37.7% injury odds per 1-unit load increase
# age:           OR = 1.11 (1.05, 1.18) per year

# 3.2 Scaled Odds Ratios: exp(beta_hat * a) 
sd_prev <- sd(players$prev_injuries)
sd_load <- sd(players$training_load)

ci_final <- confint(m_final)
or_sd_prev <- exp(c(coef(m_final)["prev_injuries"], ci_final["prev_injuries", ]) * sd_prev)
or_sd_load <- exp(c(coef(m_final)["training_load"], ci_final["training_load", ]) * sd_load)

rbind(
  prev_injuries_1SD = c(SD = sd_prev, OR = or_sd_prev[1], L95 = or_sd_prev[2], U95 = or_sd_prev[3]),
  training_load_1SD = c(SD = sd_load, OR = or_sd_load[1], L95 = or_sd_load[2], U95 = or_sd_load[3])
)
# Standardized 1-SD ORs (holding age and other predictor constant):

# prev_injuries (SD = 1.085): OR = 1.74 (95% CI: 1.44, 2.12) -> +74.1% injury odds per 1-SD increase.
# training_load (SD = 1.005): OR = 1.38 (95% CI: 1.11, 1.72) -> +38.0% injury odds per 1-SD increase.

#prev_injuries produces almost double % increase in injury odds compared to training_load

# 3.3 Comparing two player profiles via cov.unscaled 
# Profile A: prev_injuries = 2, training_load = 1
# Profile B: prev_injuries = 0, training_load = 4 (both same age)
cov_mat <- summary(m_final)$cov.unscaled  # (X^T W X)^(-1) since phi = 1
b_hat   <- coef(m_final)

# Linear predictor difference: eta_A - eta_B = 2*beta_prev - 3*beta_load
diff_est <- unname(2 * b_hat["prev_injuries"] - 3 * b_hat["training_load"])
diff_se  <- sqrt(4 * cov_mat["prev_injuries", "prev_injuries"] +
                   9 * cov_mat["training_load", "training_load"] -
                   2 * 2 * 3 * cov_mat["prev_injuries", "training_load"])

ci_diff_logodds <- diff_est + c(-1.96, 1.96) * diff_se
exp(c(OR_A_vs_B = diff_est,
      L95 = unname(ci_diff_logodds[1]),
      U95 = unname(ci_diff_logodds[2])))
# OR= 1.064, 95% CI:(0.51,2.23)
# 1 lies inside CI 
# so no statistically significant difference in injury odds between A and B at 5% level
# Profile A has comparable odds of injury to Profile B.

# 3.4 Fitted probability curves across prev_injuries and training_load 
grid_pred <- expand.grid(
  prev_injuries = 0:4,
  training_load = c(1, 3, 5),
  age = mean(players$age) # age fixed at sample mean= 25.06
)
grid_pred$pred_prob <- predict(m_final, newdata = grid_pred, type = "response")
grid_pred
prob_table <- xtabs(round(pred_prob, 3) ~ prev_injuries + training_load, data = grid_pred)
prob_table

# plot to visualise better:
matplot(0:4, prob_table, type = "b", pch = 16:18, lty = 1:3, col = c("steelblue", "darkorange", "firebrick"),
        xlab = "Previous Injuries", ylab = "Predicted Injury Probability",
        main = "Fitted Injury Probability by Previous Injuries and Training Load (Mean Age = 25.06)",
        ylim = c(0, 0.7))
legend("topleft", legend = paste("Load =", colnames(prob_table)),
       col = c("steelblue", "darkorange", "firebrick"), lty = 1:3, pch = 16:18, bty = "n")

# Increasing prev_injuries from 0 to 4 raises predicted probability from 0.056 to 0.314 (load=1), 0.101 to 0.464 (load=3), and 0.175 to 0.622 (load=5).
# Because m_final is additive on the logit scale, identical training_load jumps (1 to 5) produce steeper probability increases when prev_injuries is already high.


# 4. MODEL DIAGNOSTICS FOR FINAL GLM

res_std <- rstandard(m_final)        
lev     <- hatvalues(m_final)         
cooks_d <- cooks.distance(m_final)     

par(mfrow = c(2, 2))
plot(fitted(m_final), res_std,
     xlab = "Fitted probabilities", ylab = "Standardised Deviance Residuals",
     main = "m_final: Residuals vs Fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = "grey40")

qqnorm(res_std, main = "m_final: Normal Q-Q Plot")
qqline(res_std, col = "red")

plot(lev, type = "h", xlab = "Player index", ylab = "Leverage",
     main = "m_final: Leverage")
abline(h = 2 * length(coef(m_final)) / nrow(players), lty = 2, col = "red")

plot(cooks_d, type = "h", xlab = "Player index", ylab = "Cook's distance",
     main = "m_final: Cook's Distance")
abline(h = 4 / nrow(players), lty = 2, col = "red")
par(mfrow = c(1, 1))

# n = 620, p = 4 parameters including intercept
# Residuals vs Fitted & Normal Q-Q show the expected two-band structure of binary data with no extreme residual anomalies
# Leverage peaks around ~0.025 (reference line 2p/n ~ 0.013), indicating no extreme covariate outliers.
# Cook's distance stays below ~0.025 across all players, confirming no single observation exerts undue influence on m_final.

# 5. Random-intercept GLMM sensitivity check 
# (620 Players are grouped into 24 teams)

m_glmm <- glmer(injured ~ prev_injuries + training_load + age + (1 | team),
                family = binomial(link = "logit"), data = players)
summary(m_glmm)
# estimated team random-intercept variance= 0 indicates negligible variation between teams after adjusting for covariates
# fixed-effect estimates and SEs closely match m_final
# can ignore team clustering

summary(m_final)

# Compare fixed-effect estimates and standard errors between GLM and GLMM
cbind(
  GLM_est  = coef(m_final),
  GLMM_est = fixef(m_glmm),
  GLM_SE   = sqrt(diag(vcov(m_final))),
  GLMM_SE  = sqrt(diag(as.matrix(vcov(m_glmm))))
)
# GLM vs GLMM: point estimates and SEs match to ~6-7 decimal places across all terms,
# confirms 0 sensitivity to team-level random intercepts and supports m_final as a clean, parsimonious model.