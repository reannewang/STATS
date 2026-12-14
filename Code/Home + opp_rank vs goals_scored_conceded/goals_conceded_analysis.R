matches <- read.csv("data/ashford_matches.csv")
matches$home_away <- factor(matches$home_away, levels = c("Away", "Home"))

str(matches)
summary(matches)
colSums(is.na(matches))
table(matches$goals_conceded)
tapply(matches$goals_conceded, matches$home_away, mean)
tapply(matches$goals_conceded, matches$home_away, var)
cor(matches$goals_conceded, matches$opponent_rank)
dir.create("outputs", showWarnings = FALSE)

png("outputs/conceded_01_distribution.png", width = 600, height = 450)
barplot(table(matches$goals_conceded), main = "Goals conceded per match",
        xlab = "Goals conceded", ylab = "Number of matches")
dev.off()

png("outputs/conceded_02_by_venue.png", width = 600, height = 450)
boxplot(goals_conceded ~ home_away, data = matches,
        main = "Goals conceded by venue", xlab = "Venue", ylab = "Goals conceded")
dev.off()

png("outputs/conceded_03_vs_rank.png", width = 700, height = 450)
plot(matches$opponent_rank, matches$goals_conceded,
     col = ifelse(matches$home_away == "Home", "blue", "red"), pch = 16,
     xlab = "Opponent rank (1 = strongest)", ylab = "Goals conceded",
     main = "Goals conceded vs opponent rank")
legend("topright", legend = c("Home", "Away"), col = c("blue", "red"), pch = 16)
dev.off()
m0      <- glm(goals_conceded ~ 1,                        family = poisson, data = matches)
m_venue <- glm(goals_conceded ~ home_away,                family = poisson, data = matches)
m_rank  <- glm(goals_conceded ~ opponent_rank,            family = poisson, data = matches)
m_add   <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches)
m_int   <- glm(goals_conceded ~ home_away * opponent_rank, family = poisson, data = matches)

AIC(m0, m_venue, m_rank, m_add, m_int)

anova(m_venue, m_add, test = "Chisq")
anova(m_rank,  m_add, test = "Chisq")
anova(m_add,   m_int, test = "Chisq")
final <- m_add
summary(final)

sum(residuals(final, type = "pearson")^2) / df.residual(final)
pchisq(deviance(final), df.residual(final), lower.tail = FALSE)

png("outputs/conceded_04_diagnostics.png", width = 900, height = 900)
par(mfrow = c(2, 2))
plot(final)
dev.off()

which(cooks.distance(final) > 4 / nrow(matches))

ci <- confint(final)
res <- cbind(RateRatio = exp(coef(final)), exp(ci))
round(res, 3)

exp(5 * coef(final)["opponent_rank"])
exp(5 * ci["opponent_rank", ])
