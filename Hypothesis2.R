#Reliance as a Moderator for Hypothesis 2
final_data$reliance_c <- scale(
  final_data$reliance,
  center = TRUE,
  scale = FALSE
)


model2 <- lm(
  appropriateness ~ condition_dummy * reliance_c,
  data = final_data
)

plot(model2)


#plot(model2, which = 1)  # Residuals vs Fitted
#plot(model2, which = 2)  # Q-Q plot
#plot(model2, which = 3)  # Scale-Location
#plot(model2, which = 5)  # Residuals vs Leverage

library(car)


vif(model2)
shapiro.test(residuals(model2))

#Regression table 
summary(model2)

#Regression figure 
#ggplot for hypothesis 2
ggplot(
  final_data,
  aes(
    x = reliance,
    y = appropriateness,
    color = factor(condition_dummy)
  )
) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(
    x = "Reliance",
    y = "Perceived Appropriateness",
    color = "Output Condition"
  ) +
  scale_color_discrete(
    labels = c(
      "Uncertainty-Aware Output",
      "Highly Confident Output"
    )
  )


model2_robust <- lm(
  appropriateness ~
    condition_dummy +
    reliance_c +
    condition_dummy:reliance_c +
    age +
    gender +
    current_situation +
    ai_literacy +
    financial_knowledge,
  data = final_data
)

summary(model2_robust)
