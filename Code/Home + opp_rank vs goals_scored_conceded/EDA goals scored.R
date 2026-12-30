matches <- read.csv("data/ashford_matches.csv")
matches$home_away <- factor(matches$home_away, levels = c("Away", "Home"))

# Overview of goals scored
summary(matches$goals_scored)
table(matches$goals_scored)
mean(matches$goals_scored)
var(matches$goals_scored)

# Venue
tapply(matches$goals_scored, matches$home_away, mean)
tapply(matches$goals_scored, matches$home_away, var)
table(matches$home_away, matches$goals_scored)

# Opponent strength (rank 1 = strongest)
cor(matches$goals_scored, matches$opponent_rank, method = "spearman")
rank_means <- tapply(matches$goals_scored, matches$opponent_rank, mean)
rank_means

matches$opp_group <- cut(matches$opponent_rank, breaks = 3,
                         labels = c("Strong", "Middle", "Weak"))
table(matches$opp_group)
tapply(matches$goals_scored, list(matches$opp_group, matches$home_away), mean)

# Sensitivity check: excluding the 8-goal match
sub <- matches[matches$goals_scored < 8, ]
tapply(sub$goals_scored, list(sub$opp_group, sub$home_away), mean)

dir.create("outputs", showWarnings = FALSE)

png("outputs/scored_01_distribution.png", width = 600, height = 450)
barplot(table(factor(matches$goals_scored, levels = 0:8)),
        main = "Goals scored per match",
        xlab = "Goals scored", ylab = "Number of matches",
        ylim = c(0, 16))
dev.off()

png("outputs/scored_02_by_venue.png", width = 700, height = 450)
barplot(prop.table(table(matches$home_away, matches$goals_scored), 1),
        beside = TRUE, col = c("red", "blue"),
        main = "Goals scored by venue", xlab = "Goals scored",
        ylab = "Proportion of matches", ylim = c(0, 0.5))
legend("topright", legend = c("Away", "Home"), fill = c("red", "blue"))
dev.off()

png("outputs/scored_03_vs_rank.png", width = 700, height = 450)
plot(jitter(matches$opponent_rank, 0.5), jitter(matches$goals_scored, 0.5),
     col = ifelse(matches$home_away == "Home", "blue", "red"), pch = 16,
     xlab = "Opponent rank (1 = strongest)", ylab = "Goals scored",
     main = "Goals scored vs opponent rank")
lines(as.numeric(names(rank_means)), rank_means, type = "b", lwd = 2)
legend("topleft", legend = c("Home", "Away", "Mean per rank"),
       col = c("blue", "red", "black"), pch = c(16, 16, 1), lty = c(NA, NA, 1))
dev.off()

png("outputs/scored_04_interaction.png", width = 700, height = 450)
interaction.plot(matches$opp_group, matches$home_away, matches$goals_scored,
                 col = c("red", "blue"), lwd = 2, trace.label = "Venue",
                 xlab = "Opponent strength", ylab = "Mean goals scored",
                 main = "Venue x opponent strength")
dev.off()