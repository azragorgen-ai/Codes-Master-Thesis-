#Subsequent analysis 
#Model 6
model7 <- lm(
  reliance ~ condition_dummy,
  data = final_data
)

summary(model6)

#Reliance as a predictor
model7 <- lm(
  appropriateness ~ reliance,
  data = final_data
)

summary(model7)
#Figure model 6
library(ggplot2)

ggplot(
  final_data,
  aes(
    x = factor(condition_dummy),
    y = reliance
  )
) +
  geom_boxplot() +
  stat_summary(
    fun = mean,
    geom = "point",
    size = 3
  ) +
  labs(
    x = "LLM Output Format",
    y = "Reliance"
  ) +
  scale_x_discrete(
    labels = c(
      "Uncertainty-Aware",
      "Highly Confident"
    )
  ) +
  theme_minimal()


#Figure for model 7
library(ggplot2)

ggplot(
  final_data,
  aes(
    x = reliance,
    y = appropriateness
  )
) +
  geom_point() +
  geom_smooth(
    method = "lm"
  ) +
  labs(
    x = "Reliance",
    y = "Perceived Appropriateness"
  )

# Model 8
model8 <- lm(
  confidence ~ condition_dummy,
  data = final_data
)

summary(model8)

# Model 9
model9 <- lm(
  appropriateness ~ confidence,
  data = final_data
)

summary(model9)


library(ggplot2)

ggplot(
  final_data,
  aes(
    x = factor(condition_dummy),
    y = confidence
  )
) +
  geom_boxplot() +
  stat_summary(
    fun = mean,
    geom = "point",
    size = 3
  ) +
  scale_x_discrete(
    labels = c(
      "Uncertainty-Aware Output",
      "Highly Confident Output"
    )
  ) +
  labs(
    x = "LLM Output Format",
    y = "Confidence"
  ) +
  theme_minimal()

library(ggplot2)

ggplot(
  final_data,
  aes(
    x = confidence,
    y = appropriateness
  )
) +
  geom_point(alpha = 0.6) +
  geom_smooth(
    method = "lm",
    color = "blue",
    se = TRUE
  ) +
  labs(
    x = "Confidence",
    y = "Perceived Appropriateness"
  ) +
  theme_minimal()
