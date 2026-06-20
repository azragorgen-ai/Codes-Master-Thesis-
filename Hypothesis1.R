#Hypothesis testing for H1
#Means of the manipulation check
aggregate(
  manipulation_check ~ condition_dummy,
  data = final_data,
  mean
)
aggregate(
  manipulation_check ~ condition_dummy,
  data = final_data,
  function(x) c(
    N = length(x),
    Mean = mean(x),
    SD = sd(x)
  )
)
#Means for Appropriateness
aggregate(
  appropriateness ~ condition_dummy,
  data = final_data,
  mean
)
aggregate(
  appropriateness ~ condition_dummy,
  data = final_data,
  function(x) c(
    N = length(x),
    Mean = mean(x),
    SD = sd(x)
  )
)
#Simple linear regression model 1 for H1
model1 <-lm(appropriateness ~ condition_dummy,
            data = final_data)
summary(model1)

final_data$reliance_c <- scale(
  final_data$reliance,
  center = TRUE,
  scale = FALSE
)
#ggplot for figure
library(ggplot2)

ggplot(
  final_data,
  aes(
    x = condition_dummy,
    y = appropriateness
  )
) +
  geom_point() +
  geom_smooth(method = "lm")

#Homoscedasticity
plot(
  model1$fitted.values,
  residuals(model1),
  xlab = "Fitted Values",
  ylab = "Residuals"
)

abline(h = 0)

#Breusch-Pagan test
library(lmtest)

bptest(model1)

#Normality of Residuals 
#Q-Q Plot 
plot(model1, which = 2)
#Shapiro-Wilk Test
shapiro.test(
  residuals(model1)
)

#Independence of Errors
library(car)
durbinWatsonTest(model1)

wilcox.test(
  appropriateness ~ condition_dummy,
  data = final_data,
  exact = FALSE
)

model1_controls <- lm(
  appropriateness ~
    condition_dummy +
    age +
    gender +
    current_situation +
    ai_literacy +
    financial_knowledge,
  data = final_data
)
summary(model1_controls)

