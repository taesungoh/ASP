######################################################
#                                                    #
# PSET 3.                                            #
#                                                    #
######################################################
# DISCLOSURE : To write this code, I used Gemini Flash 3.6 (provided by WashU) to look up specific functions (e.g. generating uniform distributions in R or C++). After writing the code myself, I asked Gemini to proofread it and revised my code while ensuring I understood the underlying logic.

pacman::p_load(Rcpp, tidyverse)

# Q1. 
r_even <- function(x){
  return(x %% 2 == 0)
}

cppFunction('
LogicalVector r_even_rcpp(NumericVector x) {
  LogicalVector out(x.size()); 
  for (R_xlen_t i = 0; i < x.size(); ++i){
    if (NumericVector::is_na(x[i])) {
      out[i] = NA_LOGICAL;
    } else if (std::fmod(x[i], 2.0) == 0.0) {
      out[i] = TRUE;
    } else {
      out[i] = FALSE;
    }
  }
  return out;
}
')

test <- c(4, 7, 10, 15) 

r_even(test)
# [1]  TRUE FALSE  TRUE FALSE
r_even_rcpp(test)
# [1]  TRUE FALSE  TRUE FALSE

# Q2. 
stepR <- function(x){
  return(case_when(x < 0 ~ 0, 
                   x >= 0 & x < 5 ~ 1, 
                   x >= 5 ~ 2))
}

cppFunction('
NumericVector stepCpp(NumericVector x) {
  NumericVector out(x.size()); 
  for (R_xlen_t i = 0; i < x.size(); ++i){
    if (NumericVector::is_na(x[i])) {
      out[i] = NA_REAL;
    } else if (x[i] < 0) {
      out[i] = 0;
    } else if (x[i] >= 0 && x[i] < 5) {
      out[i] = 1;
    } else if (x[i] >= 5) {
      out[i] = 2;
    }
  }
  return out;
}
')

test2 <- c(-3, 0, 3, 5, 10)

stepR(test2)
# [1] 0 1 1 2 2
stepCpp(test2)
# [1] 0 1 1 2 2

# Q3
piR <- function(n_vector){
  result <- numeric(length(n_vector)) # securing the result vector
  for(i in 1:length(n_vector)){
    n <- n_vector[i]
    x <- runif(n, min = 0, max = 1)
    y <- runif(n, min = 0, max = 1)
    
    out <- (x^2 + y^2 <= 1)
    result[i] = 4 * sum(out)/n
  }
  return(result)
}

cppFunction('
NumericVector piCpp(NumericVector n_vector) {
  NumericVector result(n_vector.size());  // securing the result vector 
  for (R_xlen_t i = 0; i < n_vector.size(); ++i){
    double n = n_vector[i];
    
    double initial_count = 0.0; 
    
    for (double j = 0; j < n; ++j) {
        double x = R::runif(0.0, 1.0);
        double y = R::runif(0.0, 1.0);
        if (x * x + y * y <= 1.0){
          initial_count += 1.0; 
        }
    }
    result[i] = 4.0 * (initial_count / n);
  }
  return result;
}
')

n_vector <- c(100, 1000, 10000, 100000)

piR(n_vector)
piCpp(n_vector)

# As n increases, the estimates from both R and C++ converge toward the pi value (3.14)

# Q4
A <- matrix(runif(10000), nrow = 100, ncol = 100)
B <- matrix(runif(10000), nrow = 100, ncol = 100) 

multiplyR <- function(A, B){
  C <- matrix(0, nrow = nrow(A), ncol = ncol(B))
  i <- 1
  while(i <= nrow(A)) {
    j <- 1
    while(j <= ncol(B)) {
      C[i, j] <- sum(A[i, ] * B[ , j])
      j <- j + 1
    }
    i <- i + 1
  }
  return(C)
}

cppFunction('
NumericMatrix multiplyCpp(NumericMatrix A, NumericMatrix B) {
  int K = A.ncol(); 
  NumericMatrix out(A.nrow(), B.ncol());
  int i = 0; 
  while (i < A.nrow()){
    int j = 0; 
    while (j < B.ncol()){
      double sum = 0.0; 
      for (int k = 0; k < K; ++k){
       sum += A(i, k) * B(k, j); 
      }
      out(i, j) = sum;
      ++j;
    }
    ++i;
  }
  return out;
}
')

multiplyR(A, B)
multiplyCpp(A, B)

microbenchmark::microbenchmark(
  basic = A%*%B,
  multiplyR(A, B),
  multiplyCpp(A, B), 
  times = 30
)

# Unit: microseconds
# expr       min        lq       mean     median        uq       max neval cld
# basic    24.723    31.652   311.8091    36.4285    43.378  8153.998    30  a 
# multiplyR(A, B) 23645.233 24197.790 32420.8716 36413.5760 36943.583 40648.015    30   b
# multiplyCpp(A, B)  1796.128  1810.601  1976.5512  1841.6585  1953.076  4225.706    30  a 

# %*% is the fastest overall, and C++ is the second fastest. However, %*% has a higher maximum execution time than the C++ function.

# Q5. 
test5 <- c(10, 20, 30)

fibR <- function(n){
  return(ifelse(n < 2, n, fibR(n-1) + fibR(n-2)))
}

fibR(test5)

sourceCpp(code = '
#include <Rcpp.h>
using namespace Rcpp;

int fib_single(int n) {  
  if (n < 2) return n;
  return fib_single(n-1) + fib_single(n-2);
}

// [[Rcpp::export]]
IntegerVector fibCpp(IntegerVector x){
  IntegerVector out(x.size());
  for(R_xlen_t i = 0; i < x.size(); ++i){
    out[i] = fib_single(x[i]);
  }
  return out;
  }
')

fibCpp(test5)

microbenchmark::microbenchmark(
  fibR(test5),
  fibCpp(test5),
  times = 5
)

# Unit: milliseconds
# expr          min           lq         mean       median           uq
# fibR(test5) 13009.946447 13053.473113 14347.319781 13559.015864 14455.387794
# fibCpp(test5)     4.096392     4.097704     4.256932     4.101722     4.120459
# max neval cld
# 17658.775686     5  a 
# 4.868381     5   b

# This is because as the input number grows, the number of calculations also increases. Using Rcpp speeds up this computation.
