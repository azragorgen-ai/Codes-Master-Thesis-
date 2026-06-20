#Confidence as a Moderator for Hypothesis 3
final_data$confidence_c <- scale(
  final_data$confidence,
  center = TRUE,
  scale = FALSE
)

model3 <- lm(
  appropriateness ~ condition_dummy * confidence_c,
  data = final_data
)
plot(model3)

shapiro.test(residuals(model3))

vif(model3)

library(ggplot2)

#Regression figure
#ggplot for hypothesis 3
ggplot(
  final_data,
  aes(
    x = confidence,
    y = appropriateness,
    color = factor(condition_dummy)
  )
) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(
    x = "Confidence",
    y = "Perceived Appropriateness",
    color = "Output Condition"
  ) +
  scale_color_discrete(
    labels = c(
      "Uncertainty-Aware Output",
      "Highly Confident Output"
    )
  )


model3_robust <- lm(
  appropriateness ~
    condition_dummy +
    confidence_c +
    condition_dummy:confidence_c +
    age +
    gender +
    current_situation +
    ai_literacy +
    financial_knowledge,
  data = final_data
)

summary(model3_robust)
