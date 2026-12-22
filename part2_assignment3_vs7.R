# Part II ------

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
    # (2) using the assumption of Poisson distribution 
  # our GOAL is to estimate:
    # expected number of fish caught by the other 40 students 
    # by means of estimating lambda 

# Reference used to solve the problem ---- 
  # Using the EM steps in the tutorial created by Ryan Martin (slides 21 - 24)
  # https://homepages.math.uic.edu/~rgmartin/Teaching/Stat451/Slides/451notes04.pdf
  # we will try to recreate the steps he used to solve the censored problem
  # in the exponential distribution for the Poisson distribution. 

  # From the tutorial, we have two equations of interest: 
    # E-step: s(t) = sum(delta.i*Xi + (1 - delta.i)*E{theta}[Yi|censored])
    # M-step: Theta(t+1) = as a function of theta(t)

# The following table shows how we adapted the tutorial. 

# ---------------------------------------------------------------------------
# Using the EM steps in the tutorial created by Ryan Martin (slides 21 - 24)
#
#   Term                    Reference (exponential)     This problem (Poisson)
#
#   Model                   Yi ~ Exp(theta)             Xi ~ Poisson(lambda), 
#                                                       xi = N of fish caught by stud. i
#
#   Log likelihood          theta = n / sum(yi)         lambda = sum(xi) / n 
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
#                             * sum(1 - delta_i)         lambda = 1 -> 115 + 40 * 4.23 = 284.2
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
#      - P(X >=4) = sum{k= 4 ... k}P(X = k) = sum{k}P(X = k)
#
#   2. Expectation: 
#      E[X | X >= 4] = sum{k} k * P(X = K) / sum{k}P(X = k), k = 4, 5, ...K
#      example k =100:
#      E[X|X>=4] = (4*P(4)+5*P(5) + 6*P(6) + ...+ 100*P(100)) / (P(4) + P(5) + ...+ P(100))
#   3. All students in the condition X >= 4 have the same expectation, so we can write
#      E[value|censored] = 40*E[X | X >= 4]
#
# How to code: 
# k: number of fish caught 
# K: maximum number of fish caught 
# Poisson: P(X = k)          prob <- exp(-lambda) * lambda^fish_mis / factorial(fish_mis)
# P(X = k | X >= 4)          prob / sum(prob)
# E[X | X >= 4]              sum(fish_mis * prob) / sum(prob) 
# E-step                     40 * E[X | X >= 4]
# M-step                     (115 + result of e-step) / 100


n_fish <- c(0, 1, 2, 3)
fish_mis <- 4:100 # one student could catch between 4 and 100 fish 
n_stud_obs <- c(8, 11, 19, 22)
n_missing <- 40 
n_known <- 60 

# Question 1 ----
  # Derive the maximum likelihood estimator for the Poisson distribution mathematically, step by
  # step, demonstrating that it is equal to the sample mean of the observed data.
  
# Step 1: Joint likelihood (observations are indepentent): 
  # L(lambda) = product{i = 1 to n} [exp(-lambda) * lambda^xi / xi!]
  # L(lambda) = [exp(-n * lambda) * lambda^[product(xi)] / product(xi!)]

# Step 2: apply natural logarithm to both sides: 
  #   i from 1 to n
  #   l(lambda) = -n * lambda + sum(xi) * ln(lambda) - sum(xi)
  
# Step 3: derivative with respect to lambda: 
  #   dl(lambda)/dlambda = -n + sum(xi) / lambda 

# Step 4: equate the derivative to zero to find the maximum: 
  #   dl(lambda)/dlambda = -n + sum(xi) / lambda = 0
  #     lambda = sum{i = 1 to n}(xi) / n = x_bar = sample mean of observed data


#  Question 2 ----
# Pseudocode for the EM algorithm 
#   1. Guess an initial lambda 
#   2. E-step: calculates how many students we expect that caught 4, 5, 6... fish 
#      within the 40 students we don't know 
#   3. M-step: calculates the new lambda 
#   4. We repeat 2 with the new lambda and iterate until the difference in 
#      new_lambda - old_lambda is small 

n_fish <- c(0, 1, 2, 3) 
n_students_obs <- c(8, 11, 19, 22) 
n_students_mis <- 40 # total number of students whose count we do not know 
n_total <- sum(n_students_obs) + n_students_mis # = 100 students 

lambda <- 1 

# E-STEP FUNCTION ---------

# < ... The e-step function calculates the expectation of the number of students 
# that caught a given number of fish... >
# Input:
# - lambda: current estimate of the Poisson parameter
# - fish_mis: integer vector of number of fish caught for which student
# counts are missing
# - n_students_mis: the total number of students with missing fish counts
# Output:
# < ... the function returns the number of students that caught each value
# of fish_mis, the output has the same length of fish_mis ... >


e_step <- function(lambda, fish_mis, n_students_mis) {
  prob.vector <- exp(-lambda)*lambda^(fish_mis)/factorial(fish_mis)
  prob_conditional <- prob.vector/sum(prob.vector) # probability of catching a given N of fish
  prob_conditional*n_students_mis # expectation of catching a number of fish 
}

e_step(lambda = 2, fish_mis = fish_mis, n_students_mis = n_students_mis)

# M-STEP FUNCTION ---------
# < ... what this function does ... >
# Input:
# n_fish = 0, 1, 2, 3 
# n_stud_obs = 8, 11, 19, 22 
# fish_mis 
# expected_n_students_mis = output of e-step 
# Output:
# - updated estimate of lambda
m_step <- function(n_fish, n_stud_obs, fish_mis, expected_n_students_mis) {
  # calculate the total number of fish caught
  total_fish = sum(n_fish * n_stud_obs) + sum(fish_mis * expected_n_students_mis)
    # new lambda
    total_fish / (sum(n_students_obs) + sum(n_students_mis_exp))
}

  
# example 
fish_mis <- 4:15 

expected <- e_step(lambda = 1, fish_mis = fish_mis, 
                    n_students_mis = n_students_mis)
sum(expected) # checking - it should be = 40 
result_m_step <- m_step(fish_obs, n_stud_obs, fish_mis, expected)
sum(result_m_step)





# Question 3 
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda
converged

# Question 4 
# 4.1 large N : up to 100 
fish_mis <- 4:100
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda # = 3.1355 in 10 iterations 
converged

# 4.1 large N : up to 100 
fish_mis <- 4:100
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda # = 3.1355 in 10 iterations 
converged


# 4.2 small N : up to 5
fish_mis <- 4:5
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda # = 2.8967 in 6 iterations 
# 
sum(lambda * fish_mis) + 115


# 4.1 large N : up to 15 
fish_mis <- 4:15
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda # = 3.135503 in 15 iterations 
converged

## from 

# 4.1 large N : up to 12
fish_mis <- 4:12
lambda <- 1
tolerance <- 10^(-6)
max_iter <- 25
expect <- 0 
converged <- 0

for(i in 1:25){
  expect_n_stud <- e_step(lambda, fish_mis = fish_mis, n_students_mis = n_students_mis)
  lambda_new <- m_step(fish_obs, n_stud_obs, fish_mis, expect_n_stud)
  print(lambda_new)
  if(abs(lambda - lambda_new) < tolerance){
    lambda <- lambda_new
    converged <- 1 
    cat("Number of iterations:", i, "\n")
    cat("lambda", lambda)
    break
  }
  lambda <- lambda_new
}
lambda # = 3.135204 in 10 iterations 
converged


