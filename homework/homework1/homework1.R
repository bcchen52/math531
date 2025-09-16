#=====6=====

copier_data = read.table("copierData.txt", header=FALSE)

#a
print("Entire Dataset")
copier_data

y <- copier_data[[1]]
x <- copier_data[[2]]

#b
xbar = mean(x)
xsum = sum(x)
xsum2 = sum(x^2)
ybar = mean(y)
ysum = sum(y)
ysum2 = sum(y^2)
xysum = sum(x*y)

#B1 = Sxy/Sxx = (xysum - ybar*sumx -xbar*sumy + 45*xbar*ybar)/(xsum2 - 45*xbar^2)
#this is directly from my work from problem 1

b1 = (xysum - ybar*xsum -xbar*ysum + 45*xbar*ybar)/(xsum2 - 45*xbar^2)

#B0 = ybar - b1*xbar

b0 = ybar - b1*xbar

#now we have b0, b1

#c
model = lm(y ~ x)

b0a = coef(model)[["(Intercept)"]]
b1a = coef(model)[["x"]]

#d
plot(x,y)
abline(model)

#fits very well

#e 
#b0 corresponds to the intercept, the number of minutes spent when no copiers are serviced.
#Doesn't make sense if you assume that if you do not service a printer you cannot spend time servicing.
#However, in potential real life use case, it could be possible for time spent in service (depending on 
#how you define it) to be non zero if printers serviced are zero, say if a serviceman began driving to 
#a location but got cancelled, but all depends on how you define X and Y, but generally, Y != 0 when X = 0
#doesn't make sense in this case. 

#f

est = b0 + (5)*b1

#g

residuals = y-(b0 + (x)*b1)

sum_residuals2 = sum(residuals^2)

#RSE = sqrt(SSE/(n-p)), in this case p = 2

#=====7=====
muscle_data = read.table("MuscleMass.txt", header=FALSE)

y1 <- muscle_data[[1]] #muscle
x1 <- muscle_data[[2]] #age

model2 = lm(y1 ~ x1)

#a
summary(model2)

#b - done on paper