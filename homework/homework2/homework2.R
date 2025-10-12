#options(repos = c(CRAN = "https://cloud.r-project.org"))

#install.packages("faraway")
library(faraway) 

#=====3=====
print("=====Problem 3=====")

#3a
print("---3a---")
model3 = lm(gamble ~ sex + status + income + verbal, data = teengamb)

# Y = 22.56 + -22.12b1 + 0.05b2 + 4.96b3 - 2.96b4, in order of sex, status, income, verbal
# input coeff is 4.96, which means that on all else constant, on average, increasing income by 1 pound per week relates to a 4.96 increase in gambling expenditure in pounds per year
# if we translate to keep in one time unit, say week per year, then 1 more pound per week -> 0.095 pounds spent per week on avg all else constant
print("Model 3 Summary:")
summary(model3)

#3b
print("---3b---")
#income and status we keep
model3_reduced = lm(gamble ~ sex + income, data = teengamb)
print("Model 3 Reduced Summary:")
summary(model3_reduced)
#original has R^2 0.5267, reduced has 0.5014
#the original has slightly here adjusted R^2 and higher normal R^2 as expected, so slightly better
#but minimal adj. R^2 increase for amount of predictors, so for simplicity tradeoff, smaller model is better.

#3c
#50.14%, assuming we are talking about income and status

#3d
print("---3d---")
#I'm using original model with all predictors
cat("Max residual of Model 3:", max(residuals(model3)), "\n")
#max is 94.252

#3e 
print("---3e---")
#median is given in summary, but can calculate
cat("Median of residuals of Model 3:", median(residuals(model3)), "\n")
cat("Mean of residuals of Model 3:", mean(residuals(model3)), "\n")
#median is -1.451
#mean is 2.646e-16

#3f
print("---3f---")
cat("Correlation of residuals to predicted values of Model 3:", cor(residuals(model3), fitted(model3)), "\n")
#cor is 4.77e-17

#3g
print("---3g---")
cat("Correlation of residuals of Model 3 to income:", cor(residuals(model3), teengamb$income), "\n")
#corr is -1.99e-17


#=====4=====
print("=====Problem 4=====")
#?uswages
#wage, educ, exper

#4a
print("---4a---")
model4 = lm(wage ~ educ + exper, data = uswages)
print("Summary of Model 4:")
summary(model4)
#education coeff is 51.2, this means that all else constant, an additional year of education results in $51.2 more in weekly wages on average.

#4b
print("---4b---")
model4_log = lm(log(wage) ~ educ + exper, data = uswages)
print("Summary of Model 4 Log:")
summary(model4_log)
#education coeff is 0.091, this means that all else constant, an additional year of education increases log(weekly wages) on average by $0.091

#4c
plot(fitted(model4), resid(model4), main="wage model")
plot(fitted(model4_log), resid(model4_log), main="log(wage) model")
#if we plot residuals, we can see that the normal model has a distinct pattern in residuals (with a much smaller scale), while the residuals of log(wages)
#has a more random and well dispersed residual plot, so the log model seems more natural.
#R^2 for normal is 0.1351, R^2 for log is 0.1749, meaning that the log model explains more variance than the original.

#=====5=====
print("=====Problem 5=====")
model5 = lm(lpsa ~ ., data = prostate)
model5_wo = lm(lpsa ~ . -1, data = prostate)

Xw = model.matrix(model5)
Xwo = model.matrix(model5_wo)

#5a
print("---5a---")
#property 1
print("-Property 1-")
print("X^T*e for Model 5 with intercept (expected near 0):")
print(t(Xw)%*%residuals(model5))
print("X^T*e for Model 5 without intercept (expected near 0):")
print(t(Xwo)%*%residuals(model5_wo))
#both have near 0 values

#property 2
print("-Property 2-")
cat("Yhat^T*e for Model 5 with intercept (expected near 0):", fitted(model5)%*%residuals(model5), "\n")
cat("Yhat^T*e for Model 5 without intercept (expected near 0):", fitted(model5_wo)%*%residuals(model5_wo), "\n")
#also near 0

#property 3
print("-Property 3-")
cat("Sum of residuals for Model 5 with intercept", sum(residuals(model5)), "\n")
cat("Sum of residuals for Model 5 without intercept", sum(residuals(model5_wo)), "\n")
#with intercept, near 0, -5.8e-15
#without intercept, 0.2

#property 4
print("-Property 4-")
bw = coef(model5)
bwo = coef(model5_wo)

xbarw = colMeans(Xw)
xbarwo = colMeans(Xwo)

yw = model.response(model.frame(model5))
ywo = model.response(model.frame(model5_wo))

ywhat = fitted(model5)
ywohat = fitted(model5_wo)

ywbar = mean(yw)
ywobar = mean(ywo) #the mean

cat("Result with xbar plugged in for Model 5 with intercept:", sum(bw*xbarw), "\n")
cat("ybar for Model 5 with intercept:", ywbar, "\n")
#these equal, passes through

cat("Result with xbar plugged in for Model 5 without intercept:", sum(bwo*xbarwo), "\n")
cat("ybar for Model 5 without intercept:", ywobar, "\n")
#these are not equal, meaning it does not pass through the means

#property 5
print("-Property 5-")
cat("Mean of yhat with intercept:", mean(ywhat), "\n")
cat("ybar with intercept:", ywbar, "\n")
cat("Mean of yhat without intercept:", mean(ywohat), "\n")
cat("ybar without intercept:", ywobar, "\n")
#with intercept same, without different, same results as pre

#5b
print("---5b---")
#ANOVA decomp, SST = SSR + SSE

SSTw = sum((yw-mean(yw))^2)
SSRw = sum((ywhat-mean(yw))^2)
SSEw = sum((yw-ywhat)^2) #or simply residual
cat("SST - SSE - SSR for Model 5 with intercept (expect 0):", SSTw-SSEw-SSRw, "\n")

SSTwo = sum((ywo-mean(ywo))^2)
SSRwo = sum((ywohat-mean(ywo))^2)
SSEwo = sum((ywo-ywohat)^2)
cat("SST - SSE - SSR for Model 5 without intercept (expect not 0):", SSTwo-SSEwo-SSRwo, "\n")
#for with intercept, this holds, SST - SSR - SSE = 0, for without, ... = -0.991 != 0

#5c
print("---5c---")
#summary(model5)$r.squared
#summary(model5_wo)$r.squared
cat("R^2 for Model 5 with intercept:", 1 - (SSEw/SSTw), "\n")
cat("R^2 for Model 5 without intercept:", 1 - (SSEwo/SSTwo), "\n")
#manually computed R^2 shows that with the intercept, we have a slightly higher R^2