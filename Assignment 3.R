library(readr)
AlexandersLantern <- read.csv("~/Documents/STAT292/assignment 3/AlexandersLanternVersion3.csv")

AL <- aov(Distance ~ factor(Pair), data = AlexandersLantern)
summary(AL)

#LM = Land Mark Numbers
boxplot(Distance ~ Pair, 
        data = AlexandersLantern,
        main = "Distribution of Distance",
        xlab = "Treatment (A=LM23 B=LM68 C=LM911)",
        ylab = "Distance")
library(car)
leveneTest(Distance ~ factor(Pair), data = AlexandersLantern)

qqnorm(AL$residuals)
qqline(AL$residuals)



# Question 3 --------------------------------------------------------------

brand <- c(1,1,2,2, 3,3,4,4)
device <- c("A", "B", "C")
value <- c(17.9, 18.1, 17.8,17.8, 18.1,18.2,17.8,17.9, 
           18.2, 18.0, 18.0,18.3, 18.4, 18.1, 18.1, 18.5, 
           18.0, 17.8, 17.8,18.0, 18.1, 18.3, 18.1, 17.9)
df <- data.frame(value, rep(brand,3), rep(device,each=8)) 
colnames(df) <- c("Value","Brands","Device")

AOVBattery_Life <- aov(Value ~ factor(Device) * factor(Brands), data = df)
summary(AOVBattery_Life)

plot(x = AOVBattery_Life$fitted.values, y = AOVBattery_Life$residuals, 
     main = "Residuals vs. fitted values\n ANOVA for Battery Life data",
     xlab = "Predicted values", ylab = "Residuals")
abline(h = 0, lty = 2)

qqnorm(AOVBattery_Life$residuals)
qqline(AOVBattery_Life$residuals)

AOVBattery_Life.log <- aov(log(Value) ~ factor(Device) * factor(Brands), data = df)
summary(AOVBattery_Life.log)

plot(x = AOVBattery_Life.log$fitted.values, y = AOVBattery_Life.log$residuals, 
     main = "Residuals vs. fitted values\n ANOVA for Battery Life data",
     xlab = "Predicted values", ylab = "Residuals")
abline(h = 0, lty = 2)



?interaction.plot
#Plot 1
interaction.plot(x.factor = df$Brands,
                 trace.factor = df$Device,
                 response = df$Value, fun = mean,
                 main = "Interaction graph for improvement of battery life 
                 of certain device brands",
                 ylab = "Mean of improvement",
                 xlab = "Brands",
                 legend = TRUE, xpd = TRUE,
                 trace.label = "Device")
#Plot 2
interaction.plot(x.factor = df$Device,
                 trace.factor = df$Brands,
                 response = df$Value, fun = mean,
                 main = "Interaction graph for improvement of battery life 
                 of certain device brands",
                 ylab = "Mean of improvement",
                 xlab = "Device",
                 legend = TRUE, xpd = TRUE,
                 trace.label = 'Brands')
 


# Question 2 --------------------------------------------------------------

read.table(file = "~/Documents/STAT292/assignment 3/Apples.csv", 
           header = TRUE, sep = ",")
Apples <- read.table(file = "~/Documents/STAT292/assignment 3/Apples.csv", 
                     header = TRUE, sep = ",")
Apples

Fun.lm <- lm(Rate ~ Days, data = Apples)
Fun.lm

library(tidyverse)
ggplot(data = Apples, aes(x = Days, y = Rate)) +
  geom_point() +
  geom_smooth(method = lm) +
  labs(title = "Scatterplot of Fungal Growth", 
       subtitle = "with fitted linear regression line and 95% confidence limits",
       x = "Days", y = "Fungal Growth")

funaov <- anova(Fun.lm)
funaov
summary(Fun.lm)

plot(x = Fun.lm$fitted.values, y = rstudent(Fun.lm),
     main = "Studentized residuals vs. fitted values regression for Fungal Growth",
     xlab = "Predicted value", ylab = "Studentized residual")
abline(h = 0)
abline(h = c(-2, 2), lty = 2)

qqnorm(Fun.lm$residuals)
qqline(Fun.lm$residuals)

barplot(cooks.distance(Fun.lm),
        main = "Cook's Distances from regression for Fungal Grwoth",
        xlab = "Observation", ylab = "Cook's distance")
install.packages("olsrr")
library(olsrr)
ols_plot_cooksd_chart(Fun.lm)

apples_adjust <- Apples[-16, ]
apples_adjust

Fun.lm_adjust <- lm(Rate ~ Days, data = apples_adjust)
Fun.lm_adjust
Fun.lm

predict(Fun.lm, newdata = data.frame(Days = 120),
        interval = "prediction")

