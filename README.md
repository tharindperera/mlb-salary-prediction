# Salary Prediction Regression Model: MLB Hitters

This repository contains the statistical modeling and regression analysis project for predicting Major League Baseball (MLB) player salaries based on performance statistics and demographics. The study compares multiple statistical approaches, including Multiple Linear Regression (MLR) with and without transformations, diagnostic checking, and Logistic Regression for classification.

This project was developed for **ST 3008: Applied Statistical Models** 

---

## Project Description

Determining fair compensation for professional athletes is a complex problem involving various performance indicators, experience levels, and division details. This project uses the classic **Hitters dataset** (from the `ISLR` R package) containing statistics for 322 MLB players from the 1986 and 1987 seasons to predict player salaries.

We implemented and analyzed three distinct model architectures:
1. **Initial Multiple Linear Regression (MLR):** Built using forward variable selection. While it explained 59.35% of variance, diagnostics revealed multicollinearity and severe heteroscedasticity (non-constant variance).
2. **Refined Log-Transformed MLR:** Built using a log transformation on the response variable (`log(Salary)`) to correct heteroscedasticity. It achieved a homoscedastic residual distribution and explained 51.69% of log-salary variance with a parsimonious set of predictors.
3. **Logistic Regression Classifier:** Created by classifying salaries into binary categories ("High" vs "Low" earners using median salary as threshold). It achieved an out-of-sample prediction accuracy of **86.54%** and an AUC of **0.9747**.

---

## Key Features

* **Forward Variable Selection:** Automated and step-by-step statistical evaluation to determine the most significant predictors.
* **Multicollinearity Checks:** Detection and resolution of multicollinearity using Variance Inflation Factors (VIF).
* **Model Adequacy Diagnostics:** Residual analysis (Residuals vs Fitted plots) to verify assumptions of constant variance, linearity, and normality.
* **Outlier Detection:** Leverage values and Cook's Distance measurements to find influential data points.
* **Logistic Regression:** Logit binary classification with stratified train/test splitting, confusion matrices, and ROC/AUC curves.

---

## Models & Equations

### 1. Initial MLR Model (Untransformed Salary)
```
Salary = 591.4 - 0.006086*CRBI - 3.593*Hits + 0.02497*PutOuts - 10.64*Walks - 96.46*DivisionW + 0.005079*CRBI*Hits + 0.1150*Hits*Walks + 0.0003833*CRBI*PutOuts
```

### 2. Refined Parsimonious MLR Model (Log-Transformed Salary)
```
log(Salary) = 4.3167 + 0.0063*Hits + 0.0950*Years + 0.0003*PutOuts + 0.0057*Walks - 0.1781*DivisionW
```
*Note: Years of experience was identified as the strongest predictor.*

### 3. Logistic Regression Model (Binary Earner Category)
```
ln(p / (1-p)) = -1.263 - 0.02033*AtBat + 0.06805*Hits - 0.0386*Runs + 0.0334*Walks + 0.001326*PutOuts - 0.002491*CRuns + 0.00002496*(AtBat*CRuns)
```

---

## Repository Structure

* `All Models.R` - Consolidated R script containing all three codebases (Initial MLR, Log-MLR, and Logistic Regression).
* `SalaryDataAnalysisMLR.R` - Step-by-step model building and diagnostic code for the initial MLR.
* `LogitSalaryDataAnalysis.R.R` - Code for log-transformed MLR and logistic regression.
* `Hitters.csv` - Dataset containing MLB hitter statistics.
* `Project Report.pdf` - The final comprehensive project presentation/report outlining findings, methodology, and visualizations.

---

## Installation & Setup Instructions

To run these analyses, you must have R (and preferably RStudio) installed on your system.

1. Clone this repository to your local machine:
   ```bash
   git clone https://github.com/YourUsername/YourRepoName.git
   ```
2. Make sure the dataset `Hitters.csv` is in the same directory as the R scripts.
3. Install the required R packages by running the following command in your R console:
   ```R
   install.packages(c("car", "caret", "pROC", "ggplot2", "olsrr"))
   ```

---

## Basic Usage

1. Open RStudio.
2. Set your working directory to the project folder:
   ```R
   setwd("path/to/cloned/repository")
   ```
3. Run any of the analysis scripts. For example, to run the log-transformed MLR model:
   ```R
   source("LogitSalaryDataAnalysis.R.R")
   ```
4. View the generated diagnostic plots in the **Plots** tab to check residuals, leverage points, and ROC curves.
