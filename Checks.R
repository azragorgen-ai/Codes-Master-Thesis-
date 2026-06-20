# Reliability checks
# Save alpha results as objects
alpha_app <- alpha(select(data_clean, QID7_1, QID7_2, QID7_3, QID7_4))

alpha_rel <- alpha(select(data_clean, QID8_1, QID8_2, QID8_3, QID8_4))

alpha_conf <- alpha(select(data_clean, QID13_1, QID13_2, QID13_3, QID13_4))

alpha_manip <- alpha(select(data_clean,
                            QID14_1,
                            QID14_2,
                            uncertainty_reversed))

alpha_ai <- alpha(select(data_clean,
                         QID15_1,
                         QID15_2))

alpha_fin <- alpha(select(data_clean,
                          QID39_1,
                          QID39_2))
# Reliability Table
reliability_table <- tibble(
  Construct = c(
    "Perceived Appropriateness",
    "Reliance",
    "Confidence",
    "Manipulation Check",
    "AI Literacy",
    "Financial Knowledge"
  ),
  Items = c(4, 4, 4, 3, 2, 2),
  Cronbach_Alpha = round(c(
    alpha_app$total$raw_alpha,
    alpha_rel$total$raw_alpha,
    alpha_conf$total$raw_alpha,
    alpha_manip$total$raw_alpha,
    alpha_ai$total$raw_alpha,
    alpha_fin$total$raw_alpha
  ), 2)
)
alpha_manip_reduced <- alpha(select(data_clean, QID14_1, QID14_2))
alpha_manip_reduced$total$raw_alpha
reliability_table

#Randomization check (Pre-treatment variables)
#Age
t.test(age ~ condition_dummy,
       data = final_data)

#AI literacy 
t.test(ai_literacy ~ condition_dummy,
       data = final_data)
#Financial Knowledge 
t.test(financial_knowledge ~ condition_dummy,
       data = final_data)

#Gender
table(final_data$gender,
      final_data$condition_dummy)

chisq.test(
  table(final_data$gender,
        final_data$condition_dummy)
)

#Current situation
chisq.test(
  table(final_data$current_situation,
        final_data$condition_dummy)
)

# Means per condition
age_means <- aggregate(age ~ condition_dummy,
                       data = final_data,
                       mean)

ai_means <- aggregate(ai_literacy ~ condition_dummy,
                      data = final_data,
                      mean)

fin_means <- aggregate(financial_knowledge ~ condition_dummy,
                       data = final_data,
                       mean)

# P-values
age_p <- t.test(age ~ condition_dummy,
                data = final_data)$p.value

ai_p <- t.test(ai_literacy ~ condition_dummy,
               data = final_data)$p.value

fin_p <- t.test(financial_knowledge ~ condition_dummy,
                data = final_data)$p.value

# Create table
randomization_table <- data.frame(
  Pre_Treatment_Variable = c(
    "Age",
    "AI Literacy",
    "Financial Knowledge"
  ),
  Control_Group_Mean = round(c(
    age_means$age[age_means$condition_dummy == 0],
    ai_means$ai_literacy[ai_means$condition_dummy == 0],
    fin_means$financial_knowledge[fin_means$condition_dummy == 0]
  ), 2),
  Treatment_Group_Mean = round(c(
    age_means$age[age_means$condition_dummy == 1],
    ai_means$ai_literacy[ai_means$condition_dummy == 1],
    fin_means$financial_knowledge[fin_means$condition_dummy == 1]
  ), 2),
  P_Value = round(c(
    age_p,
    ai_p,
    fin_p
  ), 3)
)

randomization_table

#Create table for the categorial variables Gender and Current_situation 
# Gender
table(final_data$gender,
      final_data$condition_dummy)

chisq.test(
  table(final_data$gender,
        final_data$condition_dummy)
)

# Current Situation
table(final_data$current_situation,
      final_data$condition_dummy)

chisq.test(
  table(final_data$current_situation,
        final_data$condition_dummy)
)

#Manipulation check 
aggregate(manipulation_check ~ condition_dummy,
          data = final_data,
          mean)

t.test(
  manipulation_check ~ condition_dummy,
  data = final_data
)

t.test(
  manipulation_check ~ condition_dummy,
  data = final_data
)$p.value
library(dplyr)

manipulation_table <- final_data %>%
  mutate(
    Condition = ifelse(
      condition_dummy == 0,
      "Uncertainty-Aware Output",
      "Confident Output"
    )
  ) %>%
  group_by(Condition) %>%
  summarise(
    N = n(),
    Mean = round(mean(manipulation_check, na.rm = TRUE), 2),
    SD = round(sd(manipulation_check, na.rm = TRUE), 2)
  )

manipulation_table

library(tibble)
manipulation_table <- tibble(
  Condition = c(
    "Uncertainty-Aware Output",
    "Confident Output"
  ),
  N = c(53, 52),
  Mean = c(5.06, 4.01),
  Test = c(
    "t(102.66) = 4.87",
    ""
  ),
  p_value = c(
    "< .001",
    ""
  )
)

manipulation_table

#Correlation analysis 
correlation_results <- corr.test(
  final_data %>%
    select(
      appropriateness,
      reliance,
      confidence,
      ai_literacy,
      financial_knowledge,
      age
    )
)

correlation_results
round(correlation_results$r, 5)
p_values <- round(correlation_results$p, 5)

p_values
correlation_results
library(psych)

# Pearson correlations
pearson_corr <- corr.test(
  final_data %>%
    select(
      appropriateness,
      reliance,
      confidence,
      ai_literacy,
      financial_knowledge,
      age
    ),
  method = "pearson"
)

round(pearson_corr$r, 2)

#Spearman correlations
spearman_corr <- corr.test(
  final_data %>%
    select(
      appropriateness,
      reliance,
      confidence,
      ai_literacy,
      financial_knowledge,
      age
    ),
  method = "spearman"
)
p_valuesspearman <- round(spearman_corr$p, 5)

round(spearman_corr$r, 2)
p_valuesspearman

#Check normality 
shapiro.test(final_data$appropriateness)

shapiro.test(final_data$reliance)

shapiro.test(final_data$confidence)

shapiro.test(final_data$ai_literacy)

shapiro.test(final_data$financial_knowledge)

shapiro.test(final_data$age)


#Hypothesis testing for multiple regression model 
model1 <-lm(appropriateness ~ condition_dummy,
            data = final_data)
summary(model1)


final_data$reliance_c <- scale(
  final_data$reliance,
  center = TRUE,
  scale = FALSE
)
library(ggplot2)
library(dplyr)

# Create summary table
manip_plot <- final_data %>%
  mutate(
    Condition = ifelse(
      condition_dummy == 0,
      "Uncertainty-Aware Output",
      "Confident Output"
    )
  ) %>%
  group_by(Condition) %>%
  summarise(
    Mean = mean(manipulation_check, na.rm = TRUE),
    SD = sd(manipulation_check, na.rm = TRUE),
    N = n(),
    SE = SD / sqrt(N)
  )

# Create plot
ggplot(manip_plot,
       aes(x = Condition,
           y = Mean,
           fill = Condition)) +
  geom_col(width = 0.6) +
  geom_errorbar(
    aes(ymin = Mean - SE,
        ymax = Mean + SE),
    width = 0.15
  ) +
  scale_fill_manual(
    values = c(
      "Uncertainty-Aware Output" = "lightblue",
      "Confident Output" = "lightpink"
    )
  ) +
  labs(
    title = "Manipulation Check by Experimental Condition",
    x = "Condition",
    y = "Mean Manipulation Check Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# Save figure
ggsave(
  "Manipulation_Check_Figure.png",
  width = 7,
  height = 5,
  dpi = 300
)

library(ggplot2)
library(dplyr)

# Create summary table
app_plot <- final_data %>%
  mutate(
    Condition = ifelse(
      condition_dummy == 0,
      "Uncertainty-Aware Output",
      "Confident Output"
    )
  ) %>%
  group_by(Condition) %>%
  summarise(
    Mean = mean(appropriateness, na.rm = TRUE),
    SD = sd(appropriateness, na.rm = TRUE),
    N = n(),
    SE = SD / sqrt(N)
  )

# Create plot
ggplot(app_plot,
       aes(x = Condition,
           y = Mean,
           fill = Condition)) +
  geom_col(width = 0.6) +
  geom_errorbar(
    aes(ymin = Mean - SE,
        ymax = Mean + SE),
    width = 0.15
  ) +
  scale_fill_manual(
    values = c(
      "Uncertainty-Aware Output" = "lightblue",
      "Confident Output" = "lightpink"
    )
  ) +
  labs(
    title = "Perceived Appropriateness by Experimental Condition",
    x = "Condition",
    y = "Mean Appropriateness Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

# Save figure
ggsave(
  "Appropriateness_Figure.png",
  width = 7,
  height = 5,
  dpi = 300
)

aggregate(manipulation_check ~ condition_dummy,
          data = final_data,
          mean)
