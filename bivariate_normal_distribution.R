# Install needed package (if not already installed)
install.packages("mvtnorm")

library(mvtnorm)

# Define grid
x <- seq(-3, 3, length=100)
y <- seq(-3, 3, length=100)
grid <- expand.grid(x=x, y=y)

# Parameters
mu <- c(0,0)

sigma_fun <- function(rho) {
  matrix(c(1, rho, rho, 1), ncol=2)
}

# Function to compute density for a given rho
get_density <- function(rho) {
  sigma <- sigma_fun(rho)
  dmvnorm(grid, mean=mu, sigma=sigma)
}


# Plot PDF surface for rho = 0
z <- matrix(get_density(0), nrow=100, byrow=FALSE)

#par(mfrow=c(1,2))  # subplot: left = surface, right = contour

# 3D Surface plot for rho = 0
persp(x, y, z, theta = 70, phi = 45,
      expand = 0.7, col = "yellow", 
       xlab="X1", ylab="X2",
      zlab="Density",ticktype= "simple",
      main="Bivariate Normal PDF (rho=0)")

# theta = rotation angle, phi = tilt angle, expand = vertical scaling

# Values of correlation to check
rho_values <- c(0, 0.5, -0.5, 0.9, -0.9)

# Contour plots for multiple rho values
par(mfrow=c(2,3))  
for(rho in rho_values){
  z <- matrix(get_density(rho), nrow=100, byrow=FALSE)
  contour(x, y, z, main=paste("Contours (rho =", rho, ")"),
          xlab="X1", ylab="X2")
}

