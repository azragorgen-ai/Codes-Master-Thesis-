##### R code Thesis Azra Gorgen ####

library(tidyverse)
library(psych)

# 1. Load data
data_raw <- read_csv("Survey Final_27 mei 2026_14.03.csv")

# 2. Remove the first two Qualtrics rows
data <- data_raw %>%
  slice(-1, -2)

# 3. Keep only completed responses
data_clean <- data %>%
  filter(Finished == "Waar") %>%
  filter(Progress == "100") %>%
  mutate(duration = as.numeric(`Duration (in seconds)`)) %>%
  filter(duration >= 60)

# 4. Recode Likert scale answers
likert <- function(x) {
  recode(x,
         "Strongly disagree" = 1,
         "Disagree" = 2,
         "Somewhat disagree" = 3,
         "Neither agree nor disagree" = 4,
         "Somewhat agree" = 5,
         "Agree" = 6,
         "Strongly agree" = 7,
         .default = NA_real_)
}

data_clean <- data_clean %>%
  mutate(across(c(QID7_1:QID14_3, QID15_1:QID39_2), likert))

# 5. Create condition variable
# QID33 and QID26 are your two conditions.
# 0= Uncertainty-Aware output
# 1= Confident output
data_clean <- data_clean %>%
  mutate(
    condition = case_when(
      !is.na(QID33) ~ "Condition_QID33",
      !is.na(QID26) ~ "Condition_QID26",
      TRUE ~ NA_character_
    ),
    condition_dummy = case_when(
      condition == "Condition_QID33" ~ 0,
      condition == "Condition_QID26" ~ 1
    )
  )

# 6. Combine investment decision
data_clean <- data_clean %>%
  mutate(
    invest_decision = coalesce(QID33, QID26),
    invest_dummy = case_when(
      invest_decision == "Yes" ~ 1,
      invest_decision == "No" ~ 0,
      TRUE ~ NA_real_
    )
  )
#Remove row with comment 
data_clean <- data_clean %>%
  filter(!if_any(everything(), ~ grepl("I'm sooo sorry", ., ignore.case = TRUE)))

# 7. Create scale variables
data_clean <- data_clean %>%
  mutate(
    appropriateness = rowMeans(select(., QID7_1, QID7_2, QID7_3, QID7_4), na.rm = TRUE),
    reliance = rowMeans(select(., QID8_1, QID8_2, QID8_3, QID8_4), na.rm = TRUE),
    confidence = rowMeans(select(., QID13_1, QID13_2, QID13_3, QID13_4), na.rm = TRUE),
    ai_literacy = rowMeans(select(., QID15_1, QID15_2), na.rm = TRUE),
    financial_knowledge = rowMeans(select(., QID39_1, QID39_2), na.rm = TRUE)
  )

# 8. Manipulation check
data_clean <- data_clean %>%
  mutate(
    QID14_1 = as.numeric(QID14_1),
    QID14_2 = as.numeric(QID14_2),
    QID14_3 = as.numeric(QID14_3),
    
    uncertainty_reversed = 8 - QID14_3,
    
    manipulation_check = round(
      rowMeans(
        cbind(QID14_1, QID14_2, uncertainty_reversed),
        na.rm = TRUE
      ),
      2
    )
  )
# 9. Reliability checks
alpha(select(data_clean, QID7_1, QID7_2, QID7_3, QID7_4))      # appropriateness
alpha(select(data_clean, QID8_1, QID8_2, QID8_3, QID8_4))      # reliance
alpha(select(data_clean, QID13_1, QID13_2, QID13_3, QID13_4))  # confidence
# Manipulation Check
alpha(select(data_clean,
             QID14_1,
             QID14_2,
             uncertainty_reversed))

# AI Literacy
alpha(select(data_clean,
             QID15_1,
             QID15_2))

# Financial Knowledge
alpha(select(data_clean,
             QID39_1,
             QID39_2))


# 10. Final dataset
final_data <- data_clean %>%
  select(
    ResponseId,
    condition,
    condition_dummy,
    invest_decision,
    invest_dummy,
    appropriateness,
    reliance,
    confidence,
    manipulation_check,
    ai_literacy,
    financial_knowledge,
    age = (QID29),
    gender = QID30,
    current_situation = QID38,
    duration
  )%>%
  mutate(
    age = as.numeric(age)
  )

# 11. Save cleaned file
write_csv(final_data, "clean_thesis_data.csv")


