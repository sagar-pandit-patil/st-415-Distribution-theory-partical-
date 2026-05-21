#----------------------------------------------------
# Sampling from Bivariate Poisson (l1, l2, l12)
#----------------------------------------------------
# Set parameters
set.seed(123)  # for reproducibility
l1 <- 2; l2 <- 1; l12 <- 1
n <- 1000
# Generate samples
u1 <- rpois(n, l1); u2 <- rpois(n, l2); u12 <- rpois(n, l12)

X1 <- u1 + u12; X2 <- u2 + u12;

s <- cbind(X1, X2);

# Create empirical counts matrix
F <- matrix(0, max(X1) + 1, max(X2) + 1);
for (i in 0:max(X1)) {
  for (j in 0:max(X2)) {
    F[i + 1, j + 1] <- sum(X1 == i & X2 == j)
  }
}
rownames(F) <- 0:max(X1)
colnames(F) <- 0:max(X2)
cat("\n\t The empirical counts are:\n")
print(F);
# Empirical probabilities
EP <- F / n;

# Plotting 3D barplot using LatticeExtra library
install.packages("latticeExtra");
library(latticeExtra);
# Create data frame of x,y and EP and Convert 'x' and 'y' to factors
x=rep(0:max(X1), length(0:max(X2))); # To specify X axis
y=rep(0:max(X2), each=length(0:max(X1))); # To specify y axis
z=as.vector(EP);
d=data.frame(x,y,z);
d$x <- as.factor(d$x); # used so that x and y are treated as discrete categories
d$y <- as.factor(d$y);

# Plot using cloud() with panel.3dbars

cloud(z~y+x, d, panel.3d.cloud = panel.3dbars, col.facet =y+2, main="3D Bar diagram for Bivariate Poisson"
      ,screen = list(z=70, x=-60, y = 0))

#-----------------------------------------------------------------------
sm <- colMeans(s)
pm <- c(l1 + l12, l2 + l12)
svcm <- cov(s)
pvcm <- matrix(c(l1 + l12, l12, l12, l2 + l12), 2, 2)
cat("\n\t Sample and population means are: \n")
print(cbind(sm, pm))
cat("\n\t Sample and population VCMs are: \n")
colnames(pvcm) <- c("X1", "X2")
print(cbind(svcm, pvcm))
#----------------------------------------------------
# Sampling from conditional distribution of 
# X1 | X2 = gx2 where (X1, X2) ~ Bivariate Poisson (l1, l2, l12)
#----------------------------------------------------
gx2 <- 2
U1 <- rpois(n, l1)
V <- rbinom(n, gx2, l12 / (l12 + l2))
sc <- U1 + V
# Create conditional frequency distribution
cF <- table(factor(sc, levels = 0:max(sc)))
# Plot conditional distribution
barplot(cF / n, main = paste("Conditional Distribution X1 | X2 =", gx2))
# Sample and population means and variances for conditional distribution
smean <- mean(sc)
pmean <- gx2 * l12 / (l12 + l2) + l1
svar <- var(sc)
pvar <- gx2 * l12 * l2 / (l12 + l2)^2 + l1
cat(sprintf("\n\t Smean(X1 | X2 = %d)    = %f\n", gx2, smean))
cat(sprintf("\n\t E(X1 | X2 = %d)        = %f\n", gx2, pmean))
cat(sprintf("\n\t Svar(X1 | X2 = %d)     = %f\n", gx2, svar))



