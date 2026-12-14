#EDA: WEEK 4,5,6
library(tidyverse)
library(MASS)       


players <- read_csv("league_players.csv", show_col_types = FALSE) %>%
  mutate(
    team = factor(team),
    position = factor(position, levels = c("GK", "DEF", "MID", "FWD")),
    training_load_fac = factor(training_load)
  )

matches <- read_csv("ashford_matches.csv", show_col_types = FALSE) %>%
  mutate(
    home_away = factor(home_away, levels = c("Away", "Home"))
  )


# WEEK 4: BINOMIAL REGRESSION (Consider a binary outcome in the data and fit a model for it)

# Fit Binomial GLMs with canonical logit link

m1 <- glm(injured ~ prev_injuries + training_load,
          family = binomial(link = "logit"), data = players)

# Check if training_load acts linearly or differs across factor levels
m2 <- glm(injured ~ prev_injuries + training_load_fac,
          family = binomial(link = "logit"), data = players)

# LRT comparing nested models
anova(m1, m2, test = "Chisq")

# Full additive model with covariates
m3 <- glm(injured ~ prev_injuries + training_load + minutes_played +
            age + bmi + position,
          family = binomial(link = "logit"), data = players)

# Check interaction between prev_injuries and training_load
m4 <- glm(injured ~ prev_injuries * training_load + minutes_played +
            age + bmi + position,
          family = binomial(link = "logit"), data = players)

summary(m3) 
# Significant predictors: prev_injuries (est = 0.507, SE = 0.091, z = 5.55, p = 2.84e-08),
# training_load (est = 0.300, SE = 0.114, z = 2.62, p = 0.0088), age (est = 0.107, SE = 0.029, z = 3.65, p = 0.00026)

# Non-significant predictors: minutes_played (p = 0.964), bmi (p = 0.581), position levels vs GK (all p > 0.12)

# Null deviance = 594.71 (619 df), Residual deviance = 536.22 (611 df), AIC = 554.22

anova(m3, m4, test = "Chisq")

# Single-term deletions (LRT for each predictor relative to full model)
drop1(m3, test = "Chisq")

# ORs and 95% CIs: exp(beta_hat)
exp(cbind(OR = coef(m3), confint(m3)))


# WEEK 5: RESIDUALS & DIAGNOSTICS (Return to a model you have fitted and check it. What do the residuals and diagnostics tell you?)

# Deviance GOF check (note: unreliable for ungrouped binary data, n_i = 1)
1 - pchisq(deviance(m3), df.residual(m3))#0.9866

res_dev_std <- rstandard(m3)                    # Standardised deviance residuals
res_pearson <- residuals(m3, type = "pearson")  # Pearson residuals
lev         <- hatvalues(m3)                    # Leverages h_ii
cooks_d     <- cooks.distance(m3)               # Cook's distances

# Check average leverage vs p/n 
mean(lev) #0.0145
length(coef(m3)) / nrow(players) #0.0145, matches

# Diagnostic Plots 
par(mfrow = c(2, 2))

# (a) Standardised deviance residuals vs fitted values (shows two curves for binary y)
plot(fitted(m3), res_dev_std,
     xlab = "Fitted values", ylab = "Standardised Deviance Residuals",
     main = "Residuals vs Fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = "grey40")

# (b) Normal Q-Q plot of standardised deviance residuals
qqnorm(res_dev_std, main = "Normal Q-Q Plot")
qqline(res_dev_std, col = "red")

# (c) Leverage plot (compare against p/n)
plot(lev, type = "h", xlab = "Obs. number", ylab = "Leverage", main = "Leverage")
abline(h = 2 * length(coef(m3)) / nrow(players), lty = 2, col = "red")

# (d) Cook's distance plot
plot(cooks_d, type = "h", xlab = "Obs. number", ylab = "Cook's distance",
     main = "Cook's Distance")

par(mfrow = c(1, 1))


# WEEK 6: POISSON REGRESSION (Consider a count outcome and fit a model for it.)

# Fit Poisson GLM for goals_scored in ashford_matches.csv

m5 <- glm(goals_scored ~ home_away + opponent_rank,
          family = poisson(link = "log"), data = matches)
summary(m5)

# Check interaction
m6 <- glm(goals_scored ~ home_away * opponent_rank,
          family = poisson(link = "log"), data = matches)
anova(m5, m6, test = "Chisq")

# Rate Ratios exp(beta_hat) and 95% CIs
exp(cbind(Rate_Ratio = coef(m5), confint(m5)))

# Check Overdispersion: phi_hat = X^2 / Residual df
phi <- sum(residuals(m5, type = "pearson")^2) / df.residual(m5)
phi #0.9904, no evidence of overdispersion



# Diagnostics for Poisson model
par(mfrow = c(2, 2))
plot(fitted(m5), rstandard(m5),
     xlab = "Fitted values", ylab = "Standardised Deviance Residuals",
     main = "Poisson: Residuals vs Fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = "grey40")

qqnorm(rstandard(m5), main = "Poisson: Normal Q-Q")
qqline(rstandard(m5), col = "red")

plot(hatvalues(m5), type = "h", xlab = "Match number", ylab = "Leverage",
     main = "Poisson: Leverage")
plot(cooks.distance(m5), type = "h", xlab = "Match number",
     ylab = "Cook's distance", main = "Poisson: Cook's Distance")
par(mfrow = c(1, 1))
