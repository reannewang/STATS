# Ashford FC: how do venue and opponent strength affect
# goals scored and goals conceded?
matches <- read.csv("data/ashford_matches.csv")
matches$home_away <- factor(matches$home_away, levels = c("Away", "Home"))
dir.create("outputs", showWarnings = FALSE)

str(matches)
summary(matches)
colSums(is.na(matches))
table(matches$home_away)
table(matches$opponent_rank)      # each opponent played twice (home and away); no rank 9 (Ashford)

# Distributions
table(matches$goals_scored)
table(matches$goals_conceded)

# Mean vs variance
c(mean = mean(matches$goals_scored),   var = var(matches$goals_scored))
c(mean = mean(matches$goals_conceded), var = var(matches$goals_conceded))

# Venue
tapply(matches$goals_scored,   matches$home_away, mean)
tapply(matches$goals_conceded, matches$home_away, mean)

# Opponent strength
cor(matches$goals_scored,   matches$opponent_rank, method = "spearman")
cor(matches$goals_conceded, matches$opponent_rank, method = "spearman")

venue_cols <- c(Away = "red", Home = "blue")

make_plots <- function(y, label, prefix, max_goals) {
  goals <- matches[[y]]

  # Distribution
  png(paste0("outputs/", prefix, "_01_distribution.png"), width = 600, height = 450)
  barplot(table(factor(goals, levels = 0:max_goals)),
          main = paste(label, "per match"),
          xlab = label, ylab = "Number of matches")
  dev.off()

  # Venue
  png(paste0("outputs/", prefix, "_02_by_venue.png"), width = 700, height = 450)
  props <- prop.table(table(matches$home_away, factor(goals, levels = 0:max_goals)), 1)
  barplot(props, beside = TRUE, col = venue_cols, ylim = c(0, max(props) * 1.15),
          main = paste(label, "by venue"), xlab = label,
          ylab = "Proportion of matches")
  legend("topright", legend = names(venue_cols), fill = venue_cols)
  dev.off()

  # Opponent rank
  rank_means <- tapply(goals, matches$opponent_rank, mean)
  png(paste0("outputs/", prefix, "_03_vs_rank.png"), width = 700, height = 450)
  plot(jitter(matches$opponent_rank, 0.5), jitter(goals, 0.5),
       col = venue_cols[as.character(matches$home_away)], pch = 16,
       xlab = "Opponent rank (1 = strongest)", ylab = label,
       main = paste(label, "vs opponent rank"))
  lines(as.numeric(names(rank_means)), rank_means, type = "b", lwd = 2)
  legend("topleft", legend = c("Home", "Away", "Mean per rank"),
         col = c("blue", "red", "black"), pch = c(16, 16, 1), lty = c(NA, NA, 1),
         bg = "white")
  dev.off()
}

make_plots("goals_scored",   "Goals scored",   "scored",   8)
make_plots("goals_conceded", "Goals conceded", "conceded", 3)

rate_ratios <- function(model) {
  round(cbind(RateRatio = exp(coef(model)), exp(confint(model))), 3)
}

dispersion <- function(model) {
  sum(residuals(model, type = "pearson")^2) / df.residual(model)
}

# Model: goals scored
s0     <- glm(goals_scored ~ 1,                         family = poisson, data = matches)
s_ven  <- glm(goals_scored ~ home_away,                 family = poisson, data = matches)
s_rank <- glm(goals_scored ~ opponent_rank,             family = poisson, data = matches)
s_add  <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = matches)
s_int  <- glm(goals_scored ~ home_away * opponent_rank, family = poisson, data = matches)

AIC(s0, s_ven, s_rank, s_add, s_int)
anova(s_ven,  s_add, test = "Chisq")
anova(s_rank, s_add, test = "Chisq")
anova(s_add,  s_int, test = "Chisq")

final_s <- s_add
summary(final_s)
dispersion(final_s)
pchisq(deviance(final_s), df.residual(final_s), lower.tail = FALSE)

png("outputs/scored_04_diagnostics.png", width = 900, height = 900)
par(mfrow = c(2, 2))
plot(final_s)
dev.off()

cooks.distance(final_s)[cooks.distance(final_s) > 4 / nrow(matches)]

rate_ratios(final_s)
exp(5 * coef(final_s)["opponent_rank"])

# Sensitivity check: refit without the 8-goal match
no8 <- matches[matches$goals_scored < 8, ]
c(mean = mean(no8$goals_scored), var = var(no8$goals_scored))
final_s_sub <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = no8)
summary(final_s_sub)
rate_ratios(final_s_sub)

# Likelihood ratio tests for each term without the 8-goal match
s_sub_ven  <- glm(goals_scored ~ home_away,     family = poisson, data = no8)
s_sub_rank <- glm(goals_scored ~ opponent_rank, family = poisson, data = no8)
anova(s_sub_ven,  final_s_sub, test = "Chisq")   # tests rank
anova(s_sub_rank, final_s_sub, test = "Chisq")   # tests venue

# Model: goals conceded
c0     <- glm(goals_conceded ~ 1,                         family = poisson, data = matches)
c_ven  <- glm(goals_conceded ~ home_away,                 family = poisson, data = matches)
c_rank <- glm(goals_conceded ~ opponent_rank,             family = poisson, data = matches)
c_add  <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches)
c_int  <- glm(goals_conceded ~ home_away * opponent_rank, family = poisson, data = matches)

AIC(c0, c_ven, c_rank, c_add, c_int)
anova(c_ven,  c_add, test = "Chisq")
anova(c_rank, c_add, test = "Chisq")
anova(c_add,  c_int, test = "Chisq")

final_c <- c_add
summary(final_c)
dispersion(final_c)
pchisq(deviance(final_c), df.residual(final_c), lower.tail = FALSE)

png("outputs/conceded_04_diagnostics.png", width = 900, height = 900)
par(mfrow = c(2, 2))
plot(final_c)
dev.off()

which(cooks.distance(final_c) > 4 / nrow(matches))   # none

rate_ratios(final_c)
exp(5 * coef(final_c)["opponent_rank"])

# Sensitivity check: refit without the 8-goal match
final_c_sub <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = no8)
summary(final_c_sub)
rate_ratios(final_c_sub)

# Fitted goals for a mid-table opponent (rank 12)
nd <- data.frame(home_away = factor(c("Away", "Home"), levels = c("Away", "Home")),
                 opponent_rank = 12)
predict(final_s, newdata = nd, type = "response")
predict(final_c, newdata = nd, type = "response")

summary_row <- function(model, outcome) {
  rr <- rate_ratios(model)
  data.frame(Outcome = outcome,
             Term    = c("Home (vs Away)", "Opponent rank (per place)"),
             RateRatio = rr[2:3, 1],
             CI_lower  = rr[2:3, 2],
             CI_upper  = rr[2:3, 3],
             row.names = NULL)
}

results <- rbind(
  summary_row(final_s,     "Goals scored"),
  summary_row(final_s_sub, "Goals scored (excl. 8-goal match)"),
  summary_row(final_c,     "Goals conceded"),
  summary_row(final_c_sub, "Goals conceded (excl. 8-goal match)")
)
results
write.csv(results, "outputs/table1_rate_ratios.csv", row.names = FALSE)

# Figure 1: goals by opponent rank and venue, with fitted Poisson curves
set.seed(6134)   # keeps the jitter the same each run

plot_panel <- function(y, model, label) {
  cols   <- c(Away = "red", Home = "blue")
  shapes <- c(Away = 17, Home = 16)
  v <- as.character(matches$home_away)
  plot(jitter(matches$opponent_rank, 0.5), jitter(matches[[y]], 0.3),
       col = cols[v], pch = shapes[v],
       xlab = "Opponent rank (1 = strongest)", ylab = label, main = label)
  for (h in names(cols)) {
    grid <- data.frame(home_away = factor(h, levels = c("Away", "Home")),
                       opponent_rank = 1:24)
    lines(1:24, predict(model, grid, type = "response"), col = cols[h], lwd = 2)
  }
}

png("outputs/figure1.png", width = 2000, height = 900, res = 200)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot_panel("goals_scored", final_s, "Goals scored")
legend("topleft", c("Home", "Away"), col = c("blue", "red"),
       pch = c(16, 17), lwd = 2, bty = "n")
plot_panel("goals_conceded", final_c, "Goals conceded")
dev.off()
