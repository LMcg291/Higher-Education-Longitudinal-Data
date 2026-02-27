Higher Education Enrollment & Persistence Analysis
Overview

This project demonstrates a longitudinal analysis of college enrollment and student persistence across pre-pandemic, pandemic, and post-pandemic academic years using simulated administrative data.

The project illustrates:

Longitudinal enrollment tracking

Percent change calculations using SQL

Multivariable logistic regression

Interaction (difference-in-difference) modeling

Predicted probability visualization

Model diagnostics (VIF, AIC, pseudo R²)

Methods

Data generated synthetically in R

SQL queries executed via RSQLite

Logistic regression models estimated using glm()

Predicted probabilities generated using ggeffects

Key Findings

Persistence declined during Pandemic Year 1

Gradual recovery occurred in post-pandemic years

Pell-eligible students demonstrated consistently lower persistence odds

Socioeconomic gaps remained relatively stable across periods

Tools Used

R (tidyverse, broom, car, pscl, ggeffects)

SQL (SQLite via R)

ggplot2

gt (for regression tables)

<img width="1310" height="1058" alt="M2_regression_table" src="https://github.com/user-attachments/assets/75828876-f7c6-46bb-8d93-66f7f6ddc485" />



<img width="862" height="587" alt="Rplot_Predicted_Pell_Status" src="https://github.com/user-attachments/assets/9e5573bf-5163-4400-8e7b-a7878a042c7f" />
