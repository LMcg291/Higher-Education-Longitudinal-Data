#HIGHER EDUCATION DATA ANALYSIS PROJECT
#Lauren McGuire
#February, 2026

# ===============================
# SETUP
# ===============================

library(tidyverse)
library(lubridate)
library(janitor)
library(DBI)
library(RSQLite)
library(broom)

set.seed(123)

# Create SQLite connection
con <- dbConnect(SQLite(), "higher_ed_project.sqlite")

#CREATING DATA TABLES FIRST >>>>>>>>>>>>>>>>>>>>>>>>>>>>>

# ===============================
# STUDENTS TABLE
# ===============================

n_students <- 15000

students <- tibble(
  student_id = sprintf("S%05d", 1:n_students),
  
  race_ethnicity = sample(
    c("White","Black","Latino","Asian","Native","Multiracial"),
    n_students, replace = TRUE,
    prob = c(0.52,0.08,0.18,0.12,0.03,0.07)
  ),
  
  gender = sample(
    c("Female","Male","Nonbinary"),
    n_students, replace = TRUE,
    prob = c(0.52,0.46,0.02)
  ),
  
  age_at_entry = sample(17:45, n_students, replace = TRUE),
  
  pell_status = sample(
    c("Non-Pell Eligible","Pell Eligible"),
    n_students, replace = TRUE,
    prob = c(0.55,0.45)
  )
)

# ===============================
# INSTITUTIONS TABLE
# ===============================

institutions <- tibble(
  institution_id = c("CC01","CC02","UNI01","UNI02","UNI03"),
  institution_type = c(
    "Community College","Community College",
    "University","University","University"
  )
)

# ===============================
# ENROLLMENT TABLE
# ===============================

academic_years <- c(
  "2019-20","2020-21","2021-22",
  "2022-23","2023-24","2024-25"
)

enrollment <- expand_grid(
  student_id = students$student_id,
  academic_year = academic_years
) %>%
  mutate(
    academic_year_start = as.integer(str_sub(academic_year,1,4)),
    
    pandemic_period_f = case_when(
      academic_year_start == 2019 ~ "Pre-Pandemic",
      academic_year_start == 2020 ~ "Pandemic Year 1",
      academic_year_start == 2021 ~ "Pandemic Year 2",
      academic_year_start == 2022 ~ "Pandemic Year 3",
      academic_year_start == 2023 ~ "Post-Pandemic Year 1",
      academic_year_start == 2024 ~ "Post-Pandemic Year 2"
    ),
    
    pandemic_period_f = factor(
      pandemic_period_f,
      levels = c(
        "Pre-Pandemic",
        "Pandemic Year 1",
        "Pandemic Year 2",
        "Pandemic Year 3",
        "Post-Pandemic Year 1",
        "Post-Pandemic Year 2"
      ),
      ordered = TRUE
    ),
    
    institution_id = sample(
      institutions$institution_id,
      n(), replace = TRUE
    )
  )

# Enrollment probability dip
enrollment <- enrollment %>%
  mutate(
    enroll_prob = case_when(
      pandemic_period_f == "Pre-Pandemic" ~ 0.80,
      pandemic_period_f == "Pandemic Year 1" ~ 0.60,
      pandemic_period_f == "Pandemic Year 2" ~ 0.65,
      pandemic_period_f == "Pandemic Year 3" ~ 0.70,
      pandemic_period_f == "Post-Pandemic Year 1" ~ 0.75,
      pandemic_period_f == "Post-Pandemic Year 2" ~ 0.78
    ),
    
    enrolled = rbinom(n(),1,enroll_prob)
  ) %>%
  select(-enroll_prob)

# Join students for Pell adjustment
enrollment <- enrollment %>%
  left_join(students %>% select(student_id, pell_status),
            by = "student_id")

# Base persistence probabilities
enrollment <- enrollment %>%
  mutate(
    base_prob = case_when(
      pandemic_period_f == "Pre-Pandemic" ~ 0.76,
      pandemic_period_f == "Pandemic Year 1" ~ 0.67,
      pandemic_period_f == "Pandemic Year 2" ~ 0.69,
      pandemic_period_f == "Pandemic Year 3" ~ 0.71,
      pandemic_period_f == "Post-Pandemic Year 1" ~ 0.73,
      pandemic_period_f == "Post-Pandemic Year 2" ~ 0.75
    ),
    
    adjusted_prob = if_else(
      pell_status == "Pell Eligible",
      base_prob - 0.05,
      base_prob
    ),
    
    adjusted_prob = pmax(pmin(adjusted_prob,0.99),0.01),
    
    persisted = if_else(
      enrolled == 1,
      rbinom(n(),1,adjusted_prob),
      0
    )
  ) %>%
  select(student_id, academic_year, academic_year_start,
         pandemic_period_f, institution_id,
         enrolled, persisted)

#Writing tables to SQL
dbWriteTable(con,"students",students,overwrite=TRUE)
dbWriteTable(con,"institutions",institutions,overwrite=TRUE)
dbWriteTable(con,"enrollment",enrollment,overwrite=TRUE)

#MOVING ON TO MODELING >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

#Building Model Data
model_data <- dbGetQuery(con,"
SELECT e.*, 
       s.pell_status,
       s.race_ethnicity,
       s.gender,
       s.age_at_entry,
       i.institution_type
FROM enrollment e
LEFT JOIN students s ON e.student_id = s.student_id
LEFT JOIN institutions i ON e.institution_id = i.institution_id
WHERE e.enrolled = 1
")

#Creating age group categories
model_data <- model_data %>%
  mutate(
    age_group = case_when(
      age_at_entry <= 22 ~ "18–22",
      age_at_entry <= 27 ~ "23–27",
      age_at_entry <= 32 ~ "28–32",
      TRUE ~ "33+"
    )
  )

# ===============================
# DATA VALIDATION & CLEANING
# ===============================

# 1. Check dataset size
dim(model_data)

# 2. Check structure
str(model_data)

# 3. Check missingness
colSums(is.na(model_data))

# 4. Check outcome balance
model_data %>%
  count(persisted)

# 5. Check persistence rate by pandemic period
model_data %>%
  group_by(pandemic_period_f) %>%
  summarise(
    persistence_rate = mean(persisted),
    n = n()
  )

# 6. Check Pell equity gap
model_data %>%
  group_by(pandemic_period_f, pell_status) %>%
  summarise(
    persistence_rate = mean(persisted),
    n = n()
  )

# 7. Verify no empty factor levels
lapply(model_data, function(x) if(is.factor(x)) levels(x))

# 8. Check for complete separation risk
model_data %>%
  group_by(pandemic_period_f) %>%
  summarise(min_rate = min(persisted),
            max_rate = max(persisted))

# 9. Check reasonable age distribution
summary(model_data$age_at_entry)

# 10. Cross-tab major predictors with outcome
table(model_data$pandemic_period_f, model_data$persisted)
table(model_data$pell_status, model_data$persisted)

#Convert to factors and set references for models
model_data <- model_data %>%
  mutate(
    persisted = factor(persisted,levels=c(0,1),labels=c("No","Yes")),
    pandemic_period_f = relevel(factor(pandemic_period_f),"Pre-Pandemic"),
    pell_status = relevel(factor(pell_status),"Non-Pell Eligible"),
    race_ethnicity = factor(race_ethnicity),
    gender = factor(gender),
    age_group = factor(age_group),
    institution_type = factor(institution_type)
  )

#LOGISTIC REGRESSION MODEL ONE - NO INTERACTION
M1 <- glm(
  persisted ~ pandemic_period_f +
    pell_status +
    race_ethnicity +
    age_group +
    gender +
    institution_type,
  data = model_data,
  family = binomial
)

summary(M1)

#VIF CHECK
library(car)
vif(M1)

#MODEL FIT CHECK
library(pscl)
pR2(M1)

#LOGISTIC REGRESSION MODEL TWO - INTERACTION TERM INCLUDED
M2 <- glm(
  persisted ~ pandemic_period_f * pell_status +
    race_ethnicity +
    age_group +
    gender +
    institution_type,
  data = model_data,
  family = binomial
)

summary(M2)

#VIF CHECK
library(car)
vif(M2)

#MODEL FIT CHECK
library(pscl)
pR2(M2)

#Model Comparison - AIC Values
AIC(M1,M2)

#VISUALIZATION - Table for M2
library(broom)
library(dplyr)
library(stringr)

M2_table <- tidy(M2, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(str_detect(term, "pandemic_period_f|pell_status")) %>%
  select(term, estimate, conf.low, conf.high, p.value) %>%
  arrange(term)

M2_table

#Clean labels on table
M2_table <- M2_table %>%
  mutate(
    term = case_when(
      grepl("pandemic_period_f", term) ~ str_replace(term, "pandemic_period_f", ""),
      grepl("pell_statusPell Eligible", term) ~ "Pell Eligible (Main Effect)",
      TRUE ~ term
    )
  )

#Rename columns in table
colnames(M2_table) <- c(
  "Predictor",
  "Odds Ratio",
  "CI Lower",
  "CI Upper",
  "p-value"
)

M2_table

#Creating an image for the table - decided this would look more clean:
install.packages("gt")
install.packages("webshot2")

library(gt)
library(webshot2)

M2_gt <- M2_table %>%
  gt() %>%
  tab_header(
    title = "Logistic Regression Predicting Student Persistence",
    subtitle = "Odds Ratios with 95% Confidence Intervals"
  ) %>%
  fmt_number(
    columns = c("Odds Ratio", "CI Lower", "CI Upper"),
    decimals = 3
  ) %>%
  fmt_scientific(
    columns = "p-value",
    decimals = 2
  )

gtsave(M2_gt, "M2_regression_table.png")

#PREDICTED PROBABILITIES
install.packages("ggeffects")
library(ggeffects)

pred <- ggpredict(M2, terms = c("pandemic_period_f", "pell_status"))

plot(pred)