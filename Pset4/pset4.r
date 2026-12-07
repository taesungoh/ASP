######################################################
#                                                    #
# PSET 4.                                            #
#                                                    #
######################################################
# DISCLOSURE : To work through the mathematics and write the code, I used Gemini Hydrogen (provided by WashU) with the prompt, "Do not give me the answer, but help me understand the process or how to start." I also asked follow-up questions regarding the underlying concepts, such as mathematical derivations involving linear algebra. After writing the code myself, I asked Gemini to proofread it and revised my code while ensuring that I understood the underlying logic. 

pacman::p_load(emIRT, tidyverse)

# Q4. 
## Code from Lab 12 ## 
library("Rvoteview")
library('data.table')
library(pscl)
library(emIRT)

res <- voteview_search(chamber = "House", congress = 119)
rc <- voteview_download(res$id)
rc_fit <- dropRollCall(rc, dropList = list(codes = "notInLegis", lop = 0))
rc_em <- convertRC(rc_fit) # roll-call data transformation
rc_em$votes[is.na(rc_em$votes) | rc_em$votes == 9] <- 0 # removes NA/9
stopifnot(all(rc_em$votes %in% c(-1, 0, 1)))

p <- makePriors(rc_em$n, rc_em$m, 1) # prior distribution 
# n: number of congresspeople, j: number of bills, 1: dimension 
s <- getStarts(rc_em$n, rc_em$m, 1)

x0 <- rep(0, rc_em$n)
x0[rc_em$legis.data$party_code == 100] <- -1
x0[rc_em$legis.data$party_code == 200] <- 1
s$x <- matrix(x0, ncol = 1)

id2 <- binIRT(.rc = rc_em,
              .starts = s,
              .priors = p,
              .D = 1,
              .control = list(threads = 1,
                              verbose = TRUE,
                              maxit = 1000,
                              thresh = 1e-6,
                              asEM = TRUE))

id2$runtime
legis119 <- rc_em$legis.data
legis119$ideal_em <- as.numeric(id2$means$x[, 1])
## Code from Lab 12 ## 

em_new <- function(rc_em, maxit = 1000, thresh = 1e-6) {
  Y <- rc_em$votes
  Y[Y== 0] <- NA 
  Y[Y== -1] <- 0
  
  N <- nrow(Y)
  J <- ncol(Y) 
  
  mu_theta <- 0 
  tau2_theta <- 1
  
  m0 <- c(0, 0)
  V0 <- diag(1, 2)
  V0_inv <- solve(V0)
  
  party <- rc_em$legis.data$party_code
  theta <- case_when(party == 100 ~ -1, 
                     party == 200 ~ 1, 
                     TRUE ~ 0)
  alpha <- rep(1, J)
  beta  <- rep(0, J)
  
  obs <- !is.na(Y)
  idx1 <- which(Y == 1)
  idx0 <- which(Y == 0)
  
  for (iter in 1:maxit){
    theta_old <- theta
    alpha_old <- alpha
    beta_old <- beta
    
    ## E-step (eta, Z_bar update)
    eta <- outer(theta, alpha) - matrix(beta, nrow = N, ncol = J, byrow = TRUE)
    Z_bar <- matrix(NA, nrow = N, ncol = J)
    
    Z_bar[idx1] <- eta[idx1] + (dnorm(eta[idx1]))/(pnorm(eta[idx1]))
    Z_bar[idx0] <- eta[idx0] - (dnorm(eta[idx0]))/(pnorm(-eta[idx0]))
    
    ## M-step (theta, alpha, beta update)
    alpha_mat <- matrix(alpha, nrow = N, ncol = J, byrow = TRUE)
    beta_mat <- matrix(beta, nrow = N, ncol = J, byrow = TRUE)
    
    theta = (mu_theta/tau2_theta + rowSums(alpha_mat*(Z_bar + beta_mat), na.rm = TRUE))/((1/tau2_theta) + rowSums(obs * alpha_mat^2, na.rm = TRUE))
    
    for(j in 1:J){
      obs_j <- obs[, j]
      X_j <- cbind(theta[obs_j], -1)
      Z_j <- Z_bar[obs_j, j] 
      left_equation <- crossprod(X_j) + V0_inv
      right_equation <- crossprod(X_j, Z_j) + V0_inv %*% m0 
      delta_j <- solve(left_equation) %*% right_equation
      alpha[j] <- delta_j[1] 
      beta[j] <- delta_j[2]
    }
    ## set the break point (diff < threshold)
    diff <- max(abs(theta - theta_old), 
                abs(alpha - alpha_old), 
                abs(beta - beta_old))
    if(diff < thresh) break
  }
  return(list(theta = theta, alpha = alpha, beta = beta, iter = iter))
}

legis119$ideal_em_new <- em_new_result$theta

legis119$ideal_em <- as.numeric(id2$means$x[, 1])

boxplot(ideal_em ~ party_code,
        data = legis119,
        xlab = "Party Code",
        ylab = "EM Ideal Point (package)",
        col = c("blue", "red"))

boxplot(ideal_em_new ~ party_code,
        data = legis119,
        xlab = "Party Code",
        ylab = "EM Ideal Point (function)",
        col = c("blue", "red"))


