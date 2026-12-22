# Part II ------

################################################################################
# Understand the problem  ------------------------------------------------------
################################################################################
# Fishing experiment 

#  N of fish  |   N students
#    0                8
#    1               11
#    2               19
#    3               22
# >= 4               40 # 

# Problem statement ------
  # Based on: 
    # (1) 60 students whose results we know 
    # (2) 40 students that caught 4+ fish 
    # (3) using the assumption of Poisson distribution for fish caught
  # our GOAL is to estimate:
    # lambda, the expected number of fish caught per student

# Reference used to solve the problem ---- 
  # Using the EM steps in the tutorial created by Ryan Martin (slides 21 - 24)
  # https://homepages.math.uic.edu/~rgmartin/Teaching/Stat451/Slides/451notes04.pdf
  # we will try to recreate the steps he used to solve the censored problem
  # in the exponential distribution for the Poisson distribution. 

# The following table shows how we adapted the tutorial. 

# ---------------------------------------------------------------------------
# Using the EM steps in the tutorial created by Ryan Martin (slides 21 - 24)
#
#   Term                    Reference (exponential)     This problem (Poisson)
#
#   Model                   Yi ~ Exp(theta)             Xi ~ Poisson(lambda), 
#                                                       xi = N of fish caught by stud. i
#
#   Log likelihood max      theta = n / sum(yi)         lambda = sum(xi) / n 
#
#   Missing data            Yi > ci                     xi >= 4 
#
#   sum(deltai * xi)         n*xbar                     0*8 + 1*11+2*19+3*22 = 115 
#   (observed data)                                      
# 
#   sum(1-delta.i)          sum of Missing data         40 students     
#   
#   P(value | censored)                                 P(X = k | X >= 4) = P(X = k) / P(X >= 4), 
#                                                       k = 4, 5...100
#
#   E[value | censored]     xi + 1/thetaˆ(t)            E[X|X >= 4] = sum{k} k*P(X=k)/sum{k} P(X = k)
#
# E-step: s(t)              n*xbar + (1/thetaˆ(n))      115 + 40 * E[X | X >= 4]
#   tutorial.              * sum(1 - delta_i)         lambda = 1 -> 115 + 40 * 4.23 = 284.2
#                                                        lambda = 2 -> 115 + 40 * 4.52 = 295.8 
#
#  M-step                   theta^(t+1) = n / s^(t)     lambdaˆ(t+1) = sˆ(t)/100
#                                                         lambda = 1 -> sˆ(t) = 284.2 -> lambdaˆ(2) = 2.842
#                                                         lambda = 2 -> sˆ(t) = 295.8 -> lambdaˆ(2) = 2.958
#
# Iteration                 iterate update until          start lambda = 1, stop when 
#   E-M  steps                convergence                 |lambda.new - lambda| < 1e-6 
# 
#
# E[X | X >= 4] for the Poisson distribution:
#   1. Conditional probability: P(X = k | X >= 4) = P(X = k, X >= 4) / P(X >= 4)
#      - For k >= 4,{X = k} is a subset of {X >= 4}, then the intersection is P(X = k, X >= 4) = P(X = k).
#      In the original equation: 
#      - P(X = k | X >= 4) = P(X = k, X >= 4) / P(X >= 4) = P(X = k) / P(X >= 4), for k = 4, ..
#      where:
#      - P(X >=4) = sum{k= 4 ... K}P(X = k) = sum{k}P(X = k)
#
#   2. Expectation: 
#      E[X | X >= 4] = sum{k} k * P(X = k) / sum{k}P(X = k), k = 4, 5, ...K
#      example k =100:
#      E[X|X>=4] = (4*P(4)+5*P(5) + 6*P(6) + ...+ 100*P(100)) / (P(4) + P(5) + ...+ P(100))
#   3. All students in the condition X >= 4 have the same expectation, so the expected number
#      of fish is 40*E[X | X >= 4]
#
# How to code: 
# Poisson: P(X = k)          prob <- exp(-lambda) * lambda^fish_mis / factorial(fish_mis)
# P(X = k | X >= 4)          prob / sum(prob)
# E[X | X >= 4]              sum(fish_mis * prob) / sum(prob) 
# E-step = expected =        40 * P[X = k | X >= 4]: expected number of censored students with k fish in fish_mis (vector)
#                           prob/sum(prob) * 40 
# M-step =                  ( sum(n_fish * n_students_obs) + sum(fish_mis * expected)) / 100 students
#                           = (115 + sum(fish_mis*result of e-step)) / 100

# k: number of fish caught 
K <- 100 # maximum number of fish caught per student (example)
n_fish <- c(0, 1, 2, 3)
fish_mis <- 4:K # one student could catch between 4 and K = 100 fish (example)
n_students_obs <- c(8, 11, 19, 22)
n_missing <- 40 
n_known <- 60 

################################################################################
# Question 1 ------------------------------------------------------------------
################################################################################
  # Derive the maximum likelihood estimator for the Poisson distribution mathematically, step by
  # step, demonstrating that it is equal to the sample mean of the observed data.
  
# Step 1: Joint likelihood (observations are independent): 
  # L(lambda) = product{i = 1 to n} [exp(-lambda) * lambda^xi / xi!]
  # L(lambda) = [exp(-n * lambda) * lambda^[sum(xi)] / product(xi!)]

# Step 2: apply natural logarithm to both sides: 
  #   i from 1 to n
  #   l(lambda) = -n * lambda + sum(xi) * ln(lambda) - sum(ln(xi!))
  
# Step 3: derivative with respect to lambda: 
  #   dl(lambda)/dlambda = -n + sum(xi) / lambda 

# Step 4: equate the derivative to zero to find the maximum: 
  #   dl(lambda)/dlambda = -n + sum(xi) / lambda = 0
  #     lambda = sum{i = 1 to n}(xi) / n = x_bar = sample mean of observed data

# Step 5: find 2nd derivative to show it's a maximum
  # d2l/ dlambda2 = 0 + -sum(xi)/ lambda^2 < 0 - it is a maximum

################################################################################
# Data ------------------------------------------------------------------------
################################################################################

n_fish <- c(0, 1, 2, 3) # observed number of fish 
n_students_obs <- c(8, 11, 19, 22) # number of students that caught fish at each value of n_fish
n_students_mis <- 40 # total number of students whose count we do not know 
n_total <- sum(n_students_obs) + n_students_mis # = 100 students 

lambda <- 1 

################################################################################
# Question 2 ------------------------------------------------------------------
################################################################################
# Pseudocode for the EM algorithm 
#   1. Guess an initial lambda 
#   2. E-step: calculates how many students we expect that caught 4, 5, 6... fish 
#      within the 40 students we don't know 
#   3. M-step: calculate the new lambda using lambda = x_bar 
#   4. We repeat 2 and 3 with the new lambda and iterate until the absolute difference
#      of new_lambda - old_lambda is < 1e-6


# E-STEP FUNCTION ---------

# < ... The e-step function calculates the expected number of students that caught 4, 5, 6,...
# fish among the 40 we don't know ... >
# Input:
# - lambda: current estimate of the Poisson parameter
# - fish_mis: integer vector of number of fish caught for which student
# counts are missing
# - n_students_mis: the total number of students with missing fish counts
# Output:
# < ... the function returns the expected number of students that caught each value
# of fish_mis, the output has the same length of fish_mis ... >

e_step <- function(lambda, fish_mis, n_students_mis) {
  prob.vector <- exp(-lambda)*lambda^(fish_mis)/factorial(fish_mis) # Poisson probability P(x = k) for each k in fish_mis
  prob_conditional <- prob.vector/sum(prob.vector) # probability of catching a given number of fish, given X >= 4
  prob_conditional*n_students_mis # expected number of students with k fish 
}

e_step(lambda = 2, fish_mis = fish_mis, n_students_mis = n_students_mis)

# M-STEP FUNCTION ---------
# < ... This functions calculates new lambda by summing
#       observed_total + E[censored] and dividing by the total number of students ... >
# Input:
# n_fish = 0, 1, 2, 3 = observed number of fish 
# n_students_obs = 8, 11, 19, 22 = observed students 
# fish_mis = 4, 5, 6, ..., = censored number of fish caught 
# expected  = output of e-step = expected number of students for each value of fish_mis 
# Output:
# - updated estimate of lambda
m_step <- function(n_fish, n_students_obs, fish_mis, expected) {
  # calculate the total number of fish caught (observed + expected)
  total_fish = sum(n_fish * n_students_obs) + sum(fish_mis * expected)
    # new lambda = total number of fish caught / total number of students
    total_fish / (sum(n_students_obs) + sum(expected))
}

  
# Running one example, lambda = 1 
fish_mis <- 4:30 # expected number of censored fish: 4, 5, 6, ... 

# calculates the expected number of students that caught 4, 5, ..., 30 fish 
expected <- e_step(lambda = 1, fish_mis = fish_mis, 
                    n_students_mis = n_students_mis) 
round(expected,2) 
# with the first iteration with lambda = 1, we expect:
  # 32.29 students to catch 4 fish
  #  6.46 students to catch 5 fish 
  #  1.08 students to catch 6 fish 
  #  0.15 students to catch 7 fish 
  #  0.02 students to catch 8 fish 
sum(expected) # checking - total sum of students should be = 40 

result_m_step <- m_step(n_fish, n_students_obs, fish_mis, expected) 
result_m_step # the m-step recalculates the new lambda that will be used in the new iteration

################################################################################
# Question 3 ------------------------------------------------------------------
################################################################################
lambda <- 1
fish_mis <- 4:30
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- FALSE

for(i in 1:max_iter){
  # e-step: calculates the expectation of the number of students that caught a given number of fish
  expect_n_stud <- e_step(lambda, fish_mis, n_students_mis)
  # m-step: calculates the new lambda with new sample mean 
  lambda_new <- m_step(n_fish, n_students_obs, fish_mis, expect_n_stud)
  # the for loop iterates in up to max_iter iterations and stops or enters the if: 
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    # if the difference between new lambda and previous is smaller than 1e-6
    # then the R enters if code
    lambda <- lambda_new
    converged <- TRUE
    cat("The algorithm converged in", i, "iterations", "\n")
    cat("lambda =", round(lambda,3), "\n")
    break # leaves the for, so that lambda is not updated again 
  }
  lambda <- lambda_new
  if(i == max_iter){
    cat("The algorithm did not converge in", i, "iterations", "\n")
    cat("lambda =", round(lambda,3), "\n")
  }
}
lambda # = 3.136 in 10 iterations 
converged # TRUE 

################################################################################
# Question 4 ------------------------------------------------------------------
################################################################################

# Function to visualize the relationship between estimated lambda and K_max 

em_algorithm <- function(max_iter, lambda, fish_mis = fish_mis, n_students_mis = n_students_mis,
                         n_fish = n_fish, n_students_obs = n_students_obs) {
  tolerance <- 10^(-6)
  for(i in 1:max_iter){
    # e-step: calculates the expected number of students that caught a given number of fish
    expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
    # m-step: calculates the new lambda with new sample mean 
    lambda_new <- m_step(n_fish = n_fish, n_students_obs = n_students_obs, fish_mis = fish_mis, expect_n_stud)
    converged <- FALSE 
    # the for loop iterates in up to max_iter iterations and stops or enters the if: 
    if(abs(lambda - lambda_new) < tolerance){
      # if the difference between new lambda and previous is smaller than 1e-6
      # then the R enters "if"
      lambda <- lambda_new
      converged <- TRUE
      break # leaves the for, so that lambda is not updated again 
    }
    # each iteration updates the value of lambda: 
    lambda <- lambda_new 
  }
list(lambda = lambda, converged = converged, iterations = i)   # = 3.135204 in 10 iterations 
} 

# Test
example <- em_algorithm(max_iter, lambda = 1, fish_mis = 4:15, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 3.136
example
round(example$lambda, 3)# lambda = 3.136
example$converged # TRUE
example$iterations # iterations = 10 


################################################################################
# Chart: Estimated lambda x maximum number of fish caught ----------------------

k_min <- 4
k_max <- 50
lambda_vector <- 1
for(i in k_min:k_max){
  lambda_vector[i] <- em_algorithm(max_iter, lambda = 1, fish_mis = 4:i, n_students_mis = n_students_mis,
                                   n_fish = n_fish, n_students_obs = n_students_obs)$lambda # lambda = 3.136 
}
head(lambda_vector) 
library(tidyverse)
df_lambda <- data.frame(lambda = lambda_vector[k_min:k_max],
                        K = k_min:k_max)
head(df_lambda) 
df_lambda |>
  ggplot(aes(y = lambda, x = K)) + 
  geom_point() +
  xlab("K: maximum number of fish caught for unavailable data") + 
  ylab("Estimated Lambda") +
  labs(title = "Estimated Lambda vs maximum number of fish caught (censored)") +
  geom_hline(yintercept = 3.1355, linetype = "dashed", color = "blue") + 
  theme_bw()


################################################################################
# Question 4 . A ---------------------------------------------------------------

# a. What would happen to the estimate of 𝜆 when the maximum number of fish assumed in
# the EM algorithm above is much lower than the true (but unobserved) maximum?

em_algorithm(max_iter, lambda = 1, fish_mis = 4:4, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 2.75 

em_algorithm(max_iter, lambda = 1, fish_mis = 4:5, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 2.897 

# The chart shows that for low values of k_max, lambda is underestimated. 
# Why? Students that  caught 6, 7 fish will not be  represented in the expectation 
# of unobserved. 
# For example, for K_max = 4, it is assumed that all 40 students caught 4 fish, 
# so the lambda becomes = (115 + 4*40)/100 = 2.75 
(115+4*40)/100 # = 2.75

################################################################################
# Question 4 . B ---------------------------------------------------------------

# b. What would happen to the estimate of 𝜆 when the maximum number of fish assumed in
# the EM algorithm above is much higher than the true (but unobserved) maximum?

em_algorithm(max_iter, lambda = 1, fish_mis = 4:50, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 3.136 
em_algorithm(max_iter, lambda = 1, fish_mis = 4:15, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 3.136 
em_algorithm(max_iter, lambda = 1, fish_mis = 4:14, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 3.135
em_algorithm(max_iter, lambda = 1, fish_mis = 4:13, n_students_mis = n_students_mis,
             n_fish = n_fish, n_students_obs = n_students_obs) # lambda = 3.135

# for all K >= 15, lambda estimates are the same at round = 3. This means that it's safe to 
# use higher values. Why does it happen? In higher k, the Poisson probability is 
# very low, so it makes no difference if we use K_max = 20 or K_max = 100, 
# since the higher values have very low probability. 
lambda <- 3.1
poisson <- exp(-lambda)*lambda^(fish_mis)/factorial(fish_mis)
plot(fish_mis, poisson)

################################################################################
# Question 4 . C ---------------------------------------------------------------

# c. What would it mean if running the EM-algorithm multiple times with different starting
# values were to result in different estimates of 𝜆 (assuming each algorithm had converged
#                                                     according to the tolerance criterion)?

# Answer: 
# If the EM algorithm found a different estimate with different starting values,
# it would mean that the likelihood function has several maxima. 

# From slide 25 of week 15: "EM algorithms will eventually converge to a (local) solution".

# The EM algorithm may find a local maximum in the likelihood function. 
# So different starting values may lead to different local maxima with different 
# estimated lambdas. 

# This does not happen in this problem. 
# The following code just shows that with:
#         - different inputs of lambda, 
#         - up to 25 iterations and 
#         - kmax = 20, 
#         - same tolerance, 
# the lambda always converges to the same result.

k_min <- 4
k_max <- 20

lambda_input <- c(.0001, .01, 1, 2, 5, 10, 50, 100)
lambda_output <- numeric(length = length(lambda_input))

for(i in 1:length(lambda_input)){
  lambda_output[i] <- em_algorithm(max_iter, lambda = lambda_input[i], fish_mis = 4:k_max, n_students_mis = n_students_mis,
               n_fish = n_fish, n_students_obs = n_students_obs)$lambda # lambda = 3.136 
}
head(lambda_output) 
library(tidyverse)
df_new_lambda <- data.frame(lambda = lambda_output[1:length(lambda_input)],
                    lambda_input = lambda_input)
head(df_lambda) 
df_new_lambda |>
  ggplot(aes(y = lambda, x = lambda_input)) + 
  geom_point() +
  scale_x_log10() + 
  coord_cartesian(ylim = c(2.5, 3.5)) +
  geom_hline(yintercept = 3.136, linetype = "dashed", color = "blue") + 
  xlab("input lambda") + 
  ylab("Estimated Lambda (output)") +
  labs(title = "Output Lambda vs input lambda") +
  theme_bw()

# All starting points of lambda (lambda_input) converge to lambda_output = 3.136
# at K_max = 20. 





