
# Assignment 2 ------------------------------------------------------------

Lung_Cancer_Study <- matrix(c(38, 293, 475, 489, 55, 7, 12, 154, 431, 570, 129, 61),
                            nrow = 6, ncol = 2, 
                            dimnames = list(c("≥50", "25-49", "15-24", "5-14", "1-4", "None"),
                                            c("Lung Cancer", "Control")))

Lung_Cancer_Study
chisq.test(Lung_Cancer_Study, correct = FALSE)$expected


# b. ----------------------------------------------------------------------

chisq.test(Lung_Cancer_Study, correct = FALSE)
library(DescTools)
GTest(Lung_Cancer_Study, correct = "none")


# E -----------------------------------------------------------------------

prop.test(x = c(1295, 62), n = c(2462, 252), 
          alternative = "less", correct = FALSE)



# Question 4 --------------------------------------------------------------

Male_Pattern_Baldness <- read.csv("~/Documents/STAT292/Assignment 2/Male_Pattern_Baldness.csv", 
                                  header=TRUE)
View(Male_Pattern_Baldness)

MPD.ANOVA <- aov(Terminal_Increase ~ factor(Treatment), data = Male_Pattern_Baldness)
summary(MPD.ANOVA)


# D. ----------------------------------------------------------------------

boxplot(Terminal_Increase ~ Treatment, 
        data = Male_Pattern_Baldness,
        main = "Distribution of Terminal Increase",
        xlab = "Treatment (1=Placebo 2=Procyanidin B-2)",
        ylab = "Terminal Increase")

qqnorm(MPD.ANOVA$residuals)
qqline(MPD.ANOVA$residuals)

install.packages("car")
library(car)

Male_Pattern_Baldness$Treatment <- as.factor(Male_Pattern_Baldness$Treatment)

leveneTest(Terminal_Increase ~ Treatment, data = Male_Pattern_Baldness)

