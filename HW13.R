# HW 13 
# Jaden Nguyen

# set wd (I do this manually)
# read in .csv file
dragon_data <- read.csv("dragon_data.csv")

# get an idea what the data look like
ggplot(dragon_data, aes(x=size, y=acres_on_fire)) + geom_point()

# linear model for reference 
dragon_linear_model <- lm(acres_on_fire ~ size, data = dragon_data)
summary(dragon_linear_model)

#### Objective 1 ####

# variables for size influencing acres equation
y <- dragon_data$acres_on_fire
X <- cbind(1, dragon_data$size)   # add intercept correction 

# analytical solution to linear regression
b<-solve(t(X)%*%X) %*% (t(X)%*%y)
 
# intercept = -1.38 (not signif different from 0 based on linear model)
# b = slope = 1.35 meaning 1 dragon size corresponds to 1.35 acres burned
# double check this against linear model where slope = 1.35 sweet




#### Objective 2 ####

## a. grid search ## 

# using same parameters as above, don't need to set

# define grids that will be used 

# intercept (centered around 0)
intercept_grid <- seq(-2.5, 2.5, by = 0.01) 

# slope (centered around 1.5)
slope_grid <- seq(1, 2, by = 0.01)  

# compute sum squared error
sse <- function(intercept_grid, slope_grid) sum((y - (intercept_grid + slope_grid*X))^2)

# Grid search
best_sse <- Inf
best_b0 <- NA # will ID best intercpet value
best_b1 <- NA # will ID best slope value

# nested for loops to run this thing (thanks chat GPT for making this mostly)
for (intercept in intercept_grid) {
  for (slope in slope_grid) {
    current_sse <- sse(intercept, slope)
    if (current_sse < best_sse) {
      best_sse <- current_sse
      best_b0 <- intercept
      best_b1 <- slope}}}

best_b0 # -1.49, fairly close to -1.38 from analytical method
best_b1 # 1.35, same as analytical method
best_sse # sum of squared errors (minimal value possible through for loop)


## b. using optim() function ##

?optim()

# parameter definition (to overwrite the correction I used before)
y <- dragon_data$acres_on_fire
X <- dragon_data$size

# minimize sum of squared errors
sse_fn <- function(par) {
  b0 <- par[1]
  b1 <- par[2]
  sum((y - (b0 + b1*X))^2)}

# initial paramter guess
initial_parameters <- c(0, 1)  

result <- optim(initial_parameters, sse_fn)
result 
# -1.376213  1.346735
# intercept and slope are the same as above! 

## c. Verify that the optimization routine converged and is not sensitive to starting values ##

# convergence = 0 (from result output)
# cool so the optimization routine converged

# test if sensitive to starting values 

# I ran the results with each of these "initial_parameters"
# can un-comment-out to run and test them if desired
# get intercept and slope values close to the original solutions
# convergence = 0 for each run

#initial_parameters <- c(0, 1)  # -1.376213  1.346735
#initial_parameters <- c(10, 15)  # -1.527733  1.351572
#initial_parameters <- c(30, 1)  # -1.381361  1.346798
#initial_parameters <- c(-10, 10)  # -1.344967  1.345498
#initial_parameters <- c(20, 10)  # -1.400384  1.347595

#result <- optim(initial_parameters, sse_fn)
#result



#### Objective 3 ####

# same parameters (size influences acres on fire)
X <- dragon_data$size
y <- dragon_data$acres_on_fire
n <- 50 # 50 entries in original .csv file

## a. grid search ## 

# grids (used same as above)

# intercept (centered around 0)
intercept_grid <- seq(-2.5, 2.5, by = 0.01) 

# slope (centered around 1.5)
slope_grid <- seq(1, 2, by = 0.01)  


# log-likelihood (ll) function (up to constant)
loglik_fn <- function(intercept, slope) {
  sigma2 <- mean((y - (intercept + slope*X))^2)
  -n/2 * log(sigma2)} # negative for maximization as we'll use min function

best_ll <- -Inf
best_b0 <- NA
best_b1 <- NA

# nested for loop... same as above but adapted 
for (intercept in intercept_grid) {
  for (slope in slope_grid) {
    ll <- loglik_fn(intercept, slope)
    if (ll > best_ll) {
      best_ll <- ll
      best_b0 <- intercept
      best_b1 <- slope}}}

best_b0   # intercept -1.49
best_b1   # slope 1.35


## b. optimization using optim() ## 

# negative log-likelihood function
# minimize to find values

ll_fn <- function(par) {
  b0 <- par[1]
  b1 <- par[2]
  sigma2 <- mean((y - (b0 + b1*X))^2)
  n/2 * log(sigma2)}

# initial paramter guess
initial_parameters <- c(0, 1) 

# Optimize
result_ll <- optim(initial_parameters, ll_fn)
result_ll
# -1.376213  1.346735

## c. Verify that the optimization routine converged and is not sensitive to starting values ##

# convergence value is 0 so the optimization routine converged!

# test if sensitive to starting values 
# same thing as above, ran all of these starting values, still got very very similar intercept and slope outputs

#initial_parameters <- c(0, 1) # -1.376213  1.346735
#initial_parameters <- c(10, 15)  # -1.371065  1.346578
#initial_parameters <- c(30, 1)  # -1.374341  1.346682
#initial_parameters <- c(-10, 10)  # -1.374196  1.346701
#initial_parameters <- c(20, 10)  # -1.378394  1.346749

#result_ll <- optim(initial_parameters, ll_fn)
#result_ll


#### Objective 4 ####

# Intercept and slope values were VERY close between the different approaches. 

# linear model 
# intercpet -1.37
# slope 1.35

# analytical solution
# intercept -1.38
# slope 1.35

# oridnary least squares
# intercept -1.49
# slope 1.35

# maximum liklihood
# intercpet -1.49
# slope 1.35
