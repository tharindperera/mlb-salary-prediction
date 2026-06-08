Hitters <- read.csv("C:/Users/perer/OneDrive/Desktop/Hitters.csv", stringsAsFactors=TRUE)
View(Hitters)
attach(Hitters)
#colnames(Hitters)

#Plots of pairwise comparisons-----> Use arrows in plot tab to move each plot
for (i in 1:length(colnames(Hitters))){
  colName = colnames(Hitters)[i] 
  colData = Hitters[[colName]]        
  plot(colData, log(Salary), xlab = colName)
}

#Null model to be Improved by adding most significant (Forward Selection)
#1
numericalColums = c(
    "AtBat", "Hits", "HmRun", "Runs", "RBI", "Walks", "Years",
    "CAtBat", "CHits", "CHmRun", "CRuns", "CRBI", "CWalks",
    "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~", col))   
  model01 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model01)[5])     
  cat("R Squred:", summary(model01)$r.squared, "\n")
}

#CRuns is your strongest single predictor of log(Salary) according to both highest R² (0.385752) and also the lowest possible p-value (< 2.2e-16)

#2
numericalColums = c(
  "AtBat", "Hits", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns +", col))   
  model02 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model02)[5])  
}

#next best predictor to add is Hits, because it significantly improves the model (p = 2.948e-11).

#3
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits +", col))   
  model03 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model03)[5])  
}

#next best predictor to add is Years, because it significantly improves the model (p = 0.00579)

#4
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI", "Walks",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits + Years + ", col))   
  model04 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model04)[5])  
}

#next best predictor to add is PutOuts , because it significantly improves the model.(p = 0.01649)

#5
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI", "Walks",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits + Years + PutOuts + ", col))   
  model05 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model05)[5])  
}

#next best predictor to add is Walks, because it significantly improves the model. (p = 0.0447)

#6
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits + Years + PutOuts + Walks + ", col))   
  model06 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model06)[5])  
}
#next best predictor to add is AtBat , because it significantly improves the model. (p = 0.0143)

#7
numericalColums = c(
  "HmRun", "Runs", "RBI",
  "CAtBat", "CHits", "CHmRun", "CRBI", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits + Years + PutOuts + Walks + AtBat +", col))   
  model07 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model07)[5])  
}
#next best predictor to add is CWalks , because it significantly improves the model. (p = 0.0313)

#8
numericalColums = c(
  "HmRun", "Runs", "RBI",
  "CAtBat", "CHits", "CHmRun", "CRBI", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("log(Salary) ~ CRuns + Hits + Years + PutOuts + Walks + AtBat + CWalks +", col))   
  model08 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model08)[5])  
}
#At alpha = 0.05, none of the remaining predictors are statistically significant 

modelAfterFwdSelection = lm(log(Salary) ~ CRuns + Hits + Years + PutOuts + Walks + AtBat + CWalks) 
modelAfterFwdSelection

#Check the multicolinearity
library(car)
vif(modelAfterFwdSelection)

#Hits(14.510476), CRuns(14.158106), CWalks(12.957105)  and AtBat(15.540603) have very high VIF (>10) implies High multicollinearity
#High multicollinearity inflates standard errors and makes coefficient estimates unstable.

#remove AtBat
#Then New chosen model as follows: 
modelAfterEdit1 = lm(log(Salary) ~ CRuns + Hits + Years + PutOuts + Walks + CWalks) 
modelAfterEdit1
library(car)
vif(modelAfterEdit1)

#remove CRuns
#Then New chosen model as follows: 
modelAfterEdit2 = lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks) 
modelAfterEdit2
library(car)
vif(modelAfterEdit2)
# Then we get low VIF (<10) implies less multicollinearity

#Let's Consider categorical Predictor Variables
#1
anova(lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks))
modelAfterAddCatgLeague =  lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks + as.factor(League)) 
anova(modelAfterAddCatgLeague)
n=322
p=7
k=6
EssR = 102.068
EssF = 101.133
FCalc = ((EssR-EssF)/(p-k))/((EssF)/(n-p-1))
FCalc
qf(0.05,(p-k),(n-p-1),lower.tail = FALSE)
# FCalc < CV(3.871244) --> Reduced Model is adequate 

#2
anova(lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks))
modelAfterAddCatgDivision =  lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks + as.factor(Division)) 
anova(modelAfterAddCatgDivision)
n=322
p=7
k=6
EssR = 102.068
EssF = 100.026
FCalc = ((EssR-EssF)/(p-k))/((EssF)/(n-p-1))
FCalc
qf(0.05,(p-k),(n-p-1),lower.tail = FALSE)
# FCalc > CV --> Full model is adequate

modelAfterAddCatgDivision =  lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks + as.factor(Division)) 

anova(modelAfterAddCatgDivision)
summary(modelAfterAddCatgDivision)

fittedData = fitted(modelAfterAddCatgDivision)
stdResiduals = (residuals(modelAfterAddCatgDivision)/(0.391^0.5)^0.5)

#Model Adequcy 
plot(fittedData,stdResiduals,xlab = "Fitted Values",
     ylab = "Standardized Residuals",main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
#Check for outliers
plot(1:length(stdResiduals),stdResiduals,xlab = "Index",ylab = "Standard Residuals", ylim = c(-3,3))
abline(h=-2)
abline(h=2)

#now Enter Interaction Terms
#1
interactionList = c(
  "Hits*Years",
  "Hits*PutOuts",
  "Hits*Walks",
  "Hits*CWalks",
  "Hits*as.factor(Division)",
  "Years*PutOuts",
  "Years*Walks",
  "Years*CWalks",
  "Years*as.factor(Division)",
  "PutOuts*Walks",
  "PutOuts*CWalks",
  "PutOuts*as.factor(Division)",
  "Walks*CWalks",
  "Walks*as.factor(Division)",
  "CWalks*as.factor(Division)"
)
for (col in interactionList) {
  formula = as.formula(paste("log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks + as.factor(Division) + ", col))   
  modelInter1 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(modelInter1)[5])  
}

#All interaction terms tested are not significant (p > 0.05)

modelAfterAddInteractions =  lm(log(Salary) ~ Hits + Years + PutOuts + Walks + CWalks + as.factor(Division))
anova(modelAfterAddInteractions)
summary(modelAfterAddInteractions)

#After Removing Cwalks

parsimonyModel = lm(log(Salary) ~ Hits + Years + PutOuts + Walks + as.factor(Division))
anova(parsimonyModel)
summary(parsimonyModel)


fittedData = fitted(parsimonyModel)
stdResiduals = (residuals(parsimonyModel)/(0.389)^0.5)

#Model Adequcy 
plot(fittedData,stdResiduals,xlab = "Fitted Values",
     ylab = "Standardized Residuals",main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
#Check for outliers
plot(1:length(stdResiduals),stdResiduals,xlab = "Index",ylab = "Standard Residuals", ylim = c(-3,3),main = "Plot of Standard Residuals")
abline(h=-2)
abline(h=2)

#######################################################################################################
anova(parsimonyModel)
summary(parsimonyModel)

(cookDist = cooks.distance(parsimonyModel))
library(olsrr)
ols_plot_cooksd_chart(parsimonyModel,type = 2) 


(hatval = hatvalues(parsimonyModel))
(hatValues = ols_leverage(parsimonyModel))
ols_plot_resid_lev(parsimonyModel)


#install.packages("olsrr")
library(olsrr)
ols_regress(parsimonyModel)
ols_plot_diagnostics(parsimonyModel)  #Use arrow in the plot tab to see other plots 

library(car)
vif(parsimonyModel)


