#--------------------------------------------------
# Generating sample from Trinomial(n,p1,p2)
#--------------------------------------------------
set.seed(123)
n <- 10
m <- 500
p1 <- 1/3; q1 <- 1-p1
p2 <- 1/4; q2 <- 1-p2
p3 <- 1-p1-p2; q3 <- 1-p3

#------------- Simulation --------------------------
x <- rbinom(m, n, p1)
y <- numeric(m)
for(i in 1:m){
  y[i] <- rbinom(1, n - x[i], p2/(1-p1))
}
s <- cbind(x,y)

#------------- Estimation --------------------------
smean <- colMeans(s)
pmean <- c(n*p1, n*p2)
svcm <- cov(s)
pvcm <- matrix(c(n*p1*q1, -n*p1*p2,
                 -n*p1*p2, n*p2*q2), ncol=2, byrow=TRUE)

cat("\n Sample mean       :", smean,
    "\n Population mean   :", pmean, "\n")
cat("\n Sample VCM:\n"); print(svcm)
cat("\n Population VCM:\n"); print(pvcm)

#------------- Calculation of empirical probabilities ----------
N <- matrix(0, n+1, n+1)
for(i in 0:n){
  for(j in 0:n){
    N[i+1, j+1] <- sum(x==i & y==j)
  }
}
ep <- N/m

#------------- 3D Bar plot using latticeExtra -----------------
library(latticeExtra)
d <- expand.grid(x=0:n, y=0:n)
d$z <- as.vector(ep)

cloud(z ~ x * y, data=d, panel.3d.cloud=panel.3dbars,col.facet =y+2, 
      xlab="X", ylab="Y", zlab="Empirical Prob.",
      main="Empirical PMF of Trinomial",
      scales=list(arrows=FALSE, just=TRUE))

#------------- Simulation and estimation for X|Y=y0 ---------
y0 <- 2
cs <- rbinom(m, n-y0, p1/(1-p2))
cF <- table(factor(cs, levels = 0:max(cs)))
# Plot conditional distribution
barplot(cF / m, main = paste("Conditional Distribution X | Y =", y0))

scm <- mean(cs);  pcm <- (n-y0)*p1/(1-p2)
scv <- var(cs);   pcv <- (n-y0)*p1*p3/(1-p2)^2
cat(sprintf("\n Sample mean of X|Y=%d     : %f", y0, scm))
cat(sprintf("\n Population mean of X|Y=%d : %f", y0, pcm))
cat(sprintf("\n Sample variance of X|Y=%d : %f", y0, scv))
cat(sprintf("\n Population variance of X|Y=%d : %f\n", y0, pcv))

#------------- Simulation and estimation for Y|X=x0 ---------
x0 <- 1
cs <- rbinom(m, n-x0, p2/(1-p1))
scm <- mean(cs);  pcm <- (n-x0)*p2/(1-p1)
scv <- var(cs);   pcv <- (n-x0)*p2*p3/(1-p1)^2
cat(sprintf("\n Sample mean of Y|X=%d     : %f", x0, scm))
cat(sprintf("\n Population mean of Y|X=%d : %f", x0, pcm))
cat(sprintf("\n Sample variance of Y|X=%d : %f", x0, scv))
cat(sprintf("\n Population variance of Y|X=%d : %f\n", x0, pcv))

