ashford<-read.csv(file.choose())
league<-read.csv(file.choose())


ashford$home_away<-as.factor(ashford$home_away) #(home_away is non numeric)
ashford
str(ashford)
colSums(is.na(ashford))
summary(ashford)

str(league)
num_vars<-sapply(league,is.numeric)
num_vars #team and position are non numeric

#store full team names
team_lookup <- unique(data.frame(team_full = league$team,
                                 team = substr(league$team, 1, 1)))
team_lookup
#shorten team names to first letter
league$team <- factor(substr(league$team, 1, 1))

league
nlevels(league$team)  
levels(league$team)    
table(league$team)      

league$injured_f <- factor(league$injured, levels = c(0, 1), labels = c("No", "Yes"))
#injured is binary (1=yes, 0=no), so use binomial GLMs with logit link

#is previous injuries a stronger predictor (of current injuries) than training load??

league$position <- factor(league$position, levels = c("GK", "DEF", "MID", "FWD"))
league$load_f <- factor(league$training_load)
league$prev_f<-factor(pmin(league$prev_injuries,3)) #either 0,1,2,3+

#comparisons: grouped proportion and plot

summ <- function(x) {
  d <- data.frame(level = sort(unique(x)), n = as.vector(table(x)),
                  inj = as.vector(tapply(league$injured, x, sum)))
  d$prop <- d$inj / d$n; d$se <- sqrt(d$prop * (1 - d$prop) / d$n); d }
t_prev <- summ(league$prev_injuries); t_load <- summ(league$training_load)
t_prev; t_load
op <- par(mfrow = c(1, 2))
plot(t_prev$level, t_prev$prop, pch = 19, ylim = c(0, 0.7), xlab = "Previous injuries",
     ylab = "Proportion injured", main = "By previous injuries")
arrows(t_prev$level, pmax(t_prev$prop - 2 * t_prev$se, 0), t_prev$level, t_prev$prop + 2 * t_prev$se,
       angle = 90, code = 3, length = 0.05)
plot(t_load$level, t_load$prop, pch = 19, ylim = c(0, 0.7), xlab = "Training load",
     ylab = "Proportion injured", main = "By training load")
arrows(t_load$level, pmax(t_load$prop - 2 * t_load$se, 0), t_load$level, t_load$prop + 2 * t_load$se,
       angle = 90, code = 3, length = 0.05)
par(op)
cor(league$prev_injuries, league$training_load)       # predictors have correlation of 0.0623
table(prev = league$prev_injuries, load = league$training_load)
cor.test(league$prev_injuries, league$training_load)

#single predictor binomial GLMs w logit link

m0   <- glm(injured ~ 1,                            family = binomial, data = league)
m_ld <- glm(injured ~ training_load,                family = binomial, data = league)
m_pv <- glm(injured ~ prev_injuries,                family = binomial, data = league)
m_bt <- glm(injured ~ training_load + prev_injuries, family = binomial, data = league)
summary(m_ld); summary(m_pv); summary(m_bt)

#AIC 
AIC(m_ld)#587.269
AIC(m_pv)#566.714
AIC(m_bt)#558.803
#previous injuries only has lower AIC than training load only

comp <- data.frame(model    = c("null", "load only", "prev only", "load + prev"),
                   deviance = sapply(list(m0, m_ld, m_pv, m_bt), deviance),
                   AIC      = sapply(list(m0, m_ld, m_pv, m_bt), AIC))
comp$dev_reduction <- deviance(m0) - comp$deviance                 # larger = explains more
comp$pseudo_R2     <- 1 - comp$deviance / deviance(m0)             # McFadden
comp
drop1(m_bt, test = "Chisq")        # LRT for dropping each predictor from the two-predictor model
anova(m_ld, m_bt, test = "Chisq")  # does prev_injuries add to load?
anova(m_pv, m_bt, test = "Chisq")  # does load add to prev_injuries?

#odds ratios
league$load_s <- as.numeric(scale(league$training_load)) #rescale
league$prev_s <- as.numeric(scale(league$prev_injuries))
m_std <- glm(injured ~ load_s + prev_s, family = binomial, data = league)
exp(cbind(OR_per_SD = coef(m_std), confint(m_std)))    
#previous injuries OR is 1.71 per SD, training load is 1.41


#full model: minutes_played NOT included
m_full <- glm(injured ~ training_load + prev_injuries + age + position + bmi,
              family = binomial, data = league)
summary(m_full)
drop1(m_full, test = "Chisq")

m_min <- update(m_full, . ~ . + minutes_played)#with minutes played included in the full model
summary(m_min) #p=096 for minutes played
anova(m_full, m_min, test = "Chisq") #change in deviance of 0.002
AIC(m_full) #552.226
AIC(m_min) #554.224, higher AIC than m_full

#odds ratios for each term in m_full
exp(cbind(OR = coef(m_full), confint(m_full)))



anova(m_pv, glm(injured ~ prev_f, family = binomial, data = league), test = "Chisq")      # linear in prev?
anova(m_ld, glm(injured ~ load_f, family = binomial, data = league), test = "Chisq")      # linear in load?
anova(m_bt, update(m_bt, . ~ . + training_load:prev_injuries), test = "Chisq")           # interaction?
op <- par(mfrow = c(2, 2)); plot(m_full); par(op)




