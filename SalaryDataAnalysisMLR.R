Hitters <- read.csv("C:/Users/perer/OneDrive/Desktop/Hitters.csv", stringsAsFactors=TRUE)
View(Hitters)
attach(Hitters)
#colnames(Hitters)

#Plots of pairwise comparisons-----> Use arrows in plot tab to move each plot
for (i in 1:length(colnames(Hitters))){
  colName = colnames(Hitters)[i] 
  colData = Hitters[[colName]]        
  plot(colData, Salary, xlab = colName)
}

#Null model to be Improved by adding most significant (Forward Selection)
#1
numericalColums = c(
  "AtBat", "Hits", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CRBI", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~", col))   
  model01 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model01)[5])     
  cat("R Squred:", summary(model01)$r.squared, "\n")
}

#CRBI is your strongest single predictor of Salary according to both R²(0.3215) and p-value(2.2e-16)

#2
numericalColums = c(
  "AtBat", "Hits", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~ CRBI +", col))   
  model02 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model02)[5])  
}

#next best predictor to add is Hits, because it significantly improves the model.(p = 5.275e-11)

#3
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CWalks",
  "PutOuts", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~ CRBI + Hits +", col))   
  model03 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model03)[5])  
}

#next best predictor to add is PutOuts, because it significantly improves the model.(p = 0.0005143)

#4
numericalColums = c(
  "AtBat", "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts +", col))   
  model04 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model04)[5])  
}

#next best predictor to add is AtBat, because it significantly improves the model.(p =0.0026294)

#5
numericalColums = c(
  "HmRun", "Runs", "RBI", "Walks", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + AtBat +", col))   
  model05 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model05)[5])  
}

#next best predictor to add is Walks, because it significantly improves the model.(p = 0.0016547)

#6
numericalColums = c(
  "HmRun", "Runs", "RBI", "Years",
  "CAtBat", "CHits", "CHmRun", "CRuns", "CWalks", "Assists", "Errors")
for (col in numericalColums) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + AtBat + Walks +", col))   
  model06 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(model06)[5])  
}

#At alpha = 0.05, none of the remaining predictors are statistically significant 

modelAfterFwdSelection = lm(Salary ~ CRBI + Hits + PutOuts + AtBat + Walks) 
modelAfterFwdSelection

#Check the multicolinearity
library(car)
vif(modelAfterFwdSelection)

#Hits(14.227678) and AtBat(15.294325) have very high VIF (>10) implies High multicollinearity
#High multicollinearity inflates standard errors and makes coefficient estimates unstable.
#remove AtBat

#Then New chosen model as follows: 
modelAfterEdit = lm(Salary ~ CRBI + Hits + PutOuts + Walks) 
modelAfterEdit
library(car)
vif(modelAfterEdit)

#Let's Consider categorical Predictor Variables
#1
anova(lm(Salary ~ CRBI + Hits + PutOuts + Walks))
modelAfterAddCatgLeague =  lm(Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(League)) 
anova(modelAfterAddCatgLeague)
n=322
p=6
k=5
EssR = 28709807
EssF = 28598963
FCalc = ((EssR-EssF)/(p-k))/((EssF)/(n-p-1))
FCalc
qf(0.05,(p-k),(n-p-1),lower.tail = FALSE)
# FCalc(1.220879) < CV(3.871149) --> Reduced Model is adequate 

#2
anova(lm(Salary ~ CRBI + Hits + PutOuts + Walks))
modelAfterAddCatgDivision =  lm(Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division)) 
anova(modelAfterAddCatgDivision)
n=322
p=6
k=5
EssR = 28709807
EssF = 27479268
FCalc = ((EssR-EssF)/(p-k))/((EssF)/(n-p-1))
FCalc
qf(0.05,(p-k),(n-p-1),lower.tail = FALSE)
# FCalc(14.1059) > CV(3.871149) --> Full model is adequate

modelAfterAddCatgDivision =  lm(Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division)) 
anova(modelAfterAddCatgDivision)
summary(modelAfterAddCatgDivision)

fittedData = fitted(modelAfterAddCatgDivision)
stdResiduals = (residuals(modelAfterAddCatgDivision)/(111278)^0.5)

#Model Adequcy 
plot(fittedData,stdResiduals,xlab = "Fitted Values",
     ylab = "Standardized Residuals",main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
#Check for outliers
plot(1:length(stdResiduals),stdResiduals,xlab = "Index",ylab = "Standard Residuals")
abline(h=-2)
abline(h=2)

#now Enter Interaction Terms
#1
interactionList = c(
  "CRBI*Hits",
  "CRBI*PutOuts",
  "CRBI*Walks",
  "CRBI*as.factor(Division)",
  "Hits*PutOuts",
  "Hits*Walks",
  "Hits*as.factor(Division)",
  "PutOuts*Walks",
  "PutOuts*as.factor(Division)",
  "Walks*as.factor(Division)"
)
for (col in interactionList) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division) + ", col))   
  modelInter1 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(modelInter1)[5])  
}
#CRBI*Hits. It’s highly significant (2.2e-16)

#2
interactionList = c(
  "CRBI*PutOuts",
  "CRBI*Walks",
  "CRBI*as.factor(Division)",
  "Hits*PutOuts",
  "Hits*Walks",
  "Hits*as.factor(Division)",
  "PutOuts*Walks",
  "PutOuts*as.factor(Division)",
  "Walks*as.factor(Division)"
)
for (col in interactionList) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division) + CRBI*Hits +", col))   
  modelInter2 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(modelInter2)[5])  
}

#Hits*Walks It’s highly significant (4e-07)

#3
interactionList = c(
  "CRBI*PutOuts",
  "CRBI*Walks",
  "CRBI*as.factor(Division)",
  "Hits*PutOuts",
  "Hits*as.factor(Division)",
  "PutOuts*Walks",
  "PutOuts*as.factor(Division)",
  "Walks*as.factor(Division)"
)
for (col in interactionList) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division) + CRBI*Hits + Hits*Walks +", col))   
  modelInter3 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(modelInter3)[5])  
}

#CRBI*PutOuts It’s highly significant(0.0457)

#4
interactionList = c(
  "CRBI*Walks",
  "CRBI*as.factor(Division)",
  "Hits*PutOuts",
  "Hits*as.factor(Division)",
  "PutOuts*Walks",
  "PutOuts*as.factor(Division)",
  "Walks*as.factor(Division)"
)
for (col in interactionList) {
  formula = as.formula(paste("Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division) + CRBI*Hits + Hits*Walks + CRBI*PutOuts +", col))   
  modelInter4 = lm(formula, data = Hitters)            
  cat("\n Predictor:", col, "\n")
  print(anova(modelInter4)[5])  
}
# no more interactions will be added 
anova(lm(Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division)))

modelAfterAddInteractions =  lm(Salary ~ CRBI + Hits + PutOuts + Walks + as.factor(Division) + CRBI*Hits + Hits*Walks + CRBI*PutOuts)
anova(modelAfterAddInteractions)
n=322
p=9
k=6
EssR = 27479268
EssF = 21676501
FCalc = ((EssR-EssF)/(p-k))/((EssF)/(n-p-1))
FCalc
qf(0.05,(p-k),(n-p-1),lower.tail = FALSE)
# FCalc(27.84064) > CV(2.633547) --> Full model is adequate

fittedData = fitted(modelAfterAddInteractions)
stdResiduals = (residuals(modelAfterAddInteractions)/(85341)^0.5)

#Model Adequcy 
plot(fittedData,stdResiduals,xlab = "Fitted Values",
     ylab = "Standardized Residuals",main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
#Check for outliers
plot(1:length(stdResiduals),stdResiduals,xlab = "Index",ylab = "Standard Residuals", main = "Plot of Standard Residuals")
abline(h=-2)
abline(h=2)

#######################################################################################################
anova(modelAfterAddInteractions)
summary(modelAfterAddInteractions)

(cookDist = cooks.distance(modelAfterAddInteractions))
library(olsrr)
ols_plot_cooksd_chart(modelAfterAddInteractions,type = 2) 


(hatval = hatvalues(modelAfterAddInteractions))
(hatValues = ols_leverage(modelAfterAddInteractions))
ols_plot_resid_lev(modelAfterAddInteractions)


#install.packages("olsrr")
library(olsrr)
ols_regress(modelAfterAddInteractions)
ols_plot_diagnostics(modelAfterAddInteractions)  #Use arrow in the plot tab to see other plots 



