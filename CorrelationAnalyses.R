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

p_values <- round(correlation_results$p, 5)

p_values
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
round(spearman_corr$p, 3)

round(pearson_corr$r, 2)
round(pearson_corr$p, 3)

