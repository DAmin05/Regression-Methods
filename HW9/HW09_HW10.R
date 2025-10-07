#HW09_HW10.R
#For this HW problem you only need to submit 
#a. Your text output showing successful execution of the program
#   below and any graphs that are generated. 
#b. A short paragraph summarizing your results from the Lasso regression.

#Use the code below to perform Ridge and LASSO regressions on the 
#first 40 predictors in the meatspec dataset. 
#Use the glmnet package. You do not need to build training and test 
#data sets for this exercise.
#Use 10-fold Cross Validation to pick the optimal lambdas.

library(faraway)
library(glmnet)

#save graphics output in pdf - saves graph(s) in working directory
pdf(file="/Users/devamin/Desktop/R/Regression Methods/HW9")

#the dataset meatspec is found in the faraway package
data(meatspec,package="faraway")  
meatspec=meatspec[,-(41:100)]  #work with the first 40 predictors in meatspec
attach(meatspec)

set.seed(15342)

# Getting the independent variables
x_var <- as.matrix(meatspec[,(1:40)]) #includes the 40 variables V1 – V40
print(head(x_var,1L))
 
# Getting the dependent variable
y_var <- meatspec$fat

#continue with program to perform Ridge and LASSO.
# Using glmnet function to build the ridge regression in r
fit <- glmnet(x_var, y_var, alpha = 0)
# Checking the model
summary(fit)

# Using cross validation glmnet
ridge_cv <- cv.glmnet(x_var, y_var, alpha = 0) #default number of folds for CV is 10
# Best lambda value
plot(ridge_cv)
(best_lambda <- ridge_cv$lambda.min)

best_fit <- ridge_cv$glmnet.fit
print(head(best_fit,1L))

# Rebuilding the model with best lambda value
best_ridge <- glmnet(x_var, y_var, alpha = 0, lambda =  best_lambda)
print(coef(best_ridge))     #obtain the Ridge Regression coefficients at the lambda=CV best lambda 
plot(best_fit, xvar = "lambda", label = TRUE)

#repeat similar code but use alpha=1 for LASSO regression

# Using glmnet function to build the lasso regression in r
fit <- glmnet(x_var, y_var, alpha = 1)
# Checking the model
summary(fit)

# Using cross validation glmnet
lasso_cv <- cv.glmnet(x_var, y_var, alpha = 1)   #default number of folds for CV is 10
# Best lambda value
plot(lasso_cv)
(best_lambda <- lasso_cv$lambda.min)
best_fit <- lasso_cv$glmnet.fit
best_fit

# Rebuilding the model with best lambda value
best_lasso <- glmnet(x_var, y_var, alpha = 1, lambda = best_lambda)
sum(coef(best_lasso) != 0)
coef(best_lasso)               #obtain the LASSO coefficients at the lambda=CV best lambda  
#note the selected variables tend to be grouped. Is choice consistent with filter grouping?

lmod <- lm(fat ~ ., meatspec)  #obtain coefficents of OLS model
print(coef(lmod))
plot(best_fit, xvar = "lambda", label = TRUE)

##-------------------------------##
dev.off() 
