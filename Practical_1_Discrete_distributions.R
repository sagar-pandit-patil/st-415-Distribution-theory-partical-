# Que 1
# Binomial Distribution
n=10; p=0.3
x=rbinom(100,n,p)
mean_x=mean(x)  # mean of sample data
median_x=median(x) # median of sample data
q=quantile(x,probs = c(0.25,0.5,0.75)) # quartiles of sample data
cat("Quartiles of B(10,0.3) sample data\n")
print(q)
mode=as.numeric(names(which.max(table(x))))
cat("Mean:",mean_x,"\nMedian:",median_x,"\nMode:",mode,"\n")
p_hat=mean_x/n # Estimate of p
cat("Estimate of p is ",p_hat,"\n")

# Que 2
# Poisson Distribution
n=100
x1=rpois(100,25)
x_bar=mean(x1)
s_sq=(n-1)*var(x1)/n
s_median=median(x1)
cat("Mean:",x_bar,"\nS^2:",s_sq,"\nMedian:",s_median,"\n")

#Que 3
# X~H(200,160,4)
# For Hypergeometric distribution in R parameters are m=M and n=N-M
m=160; n=40; k=4
p_1=1-phyper(3,m,n,k) # or phyper(3,m,n,k,lower.tail = F)
p_2=dhyper(0,m,n,k) 
p_3=dhyper(2,m,n,k) # P(1<X<3)=P(X=2)
cat("P(X <= 3)",p_1,"\nP(X < 1)",p_2,"\nP(1 <X< 3)",p_3,"\n")

#Que 4
#Y~Binomial(6,1/2)
n=6; p=0.5
p_1=1-pbinom(2,n,p) # or pbinom(3,n,p,lower.tail = T)
p_2=dbinom(4,n,p)
cat("P(X >= 3)",p_1,"\nP(X = 4)",p_2,"\n")

# Que 5
# Plot the PMFs
# i)
X=0:10
n=10
y1=dbinom(X,n,0.3)
y2=dbinom(X,n,0.5)
y3=dbinom(X,n,0.75)

plot(X,y1,type="l",lwd=2,col="blue",ylim = c(0,max(y1,y2,y3)),
     ylab="P(X=x)",xlab="x")
lines(X,y2,col="red")
lines(X,y3,col="orange")
legend("bottomright",legend = c("B(10,0.3)","B(10,0.5)","B(10,0.75)"),
       col=c("blue","red","orange"),lwd=2)
# ii)
x1=0:10
p1=dbinom(x1,10,0.5)
x2=0:50
p2=dbinom(x2,50,0.5)
plot(x1,p1,type="l",lwd=2,col="blue",ylim = c(0,max(p1,p2)),
     xlim = c(0,50),ylab="P(X=x)",xlab="x")
lines(x2,p2,col="red")
legend("topright",legend = c("B(10,0.5)","B(50,0.5)"),
       col=c("blue","red"),lwd=2)

cat('Plot shows that as the number of trials n increases, the Binomial distribution becomes more symmetric and approaches to a Normal distribution.')

# iii)
x3=0:5
p3=dbinom(x3,5,0.3)
x4=0:50
p4=dpois(x4,15)
plot(x3,p3,type="l",lwd=2,col="blue",ylim = c(0,max(p3,p4)),
     xlim = c(0,50),ylab="P(X=x)",xlab="x")
lines(x4,p4,col="red")
legend("topright",legend = c("B(5,0.3)","Poisson(λ=15)"),
       col=c("blue","red"),lwd=2)


# iv) Poisson aprroximation to Normal Distribution.
x7=0:100
p7=dpois(x7,10)
p8=dpois(x7,50)
plot(x7,p7,type="l",lwd=2,col="blue",ylim = c(0,max(p7,p8)),
     xlim = c(0,100),ylab="P(X=x)",xlab="x")
lines(x7,p8,col="red")
legend("topright",legend = c("Poisson(λ=10)","Poisson(λ=50)"),
       col=c("blue","red"),lwd=2)
cat('The graph shows that as lambda increases, the Poisson distribution becomes 
    more symmetric and approaches a normal distribution.')

# Binomial approximation to Poisson Distribution.
x5=0:50; n=50; p=0.05; lambda=n*p
p5=dbinom(x5,n,p)
x6=0:100
p6=dpois(x6,lambda)
plot(x5,p5,type="l",lwd=2,col="blue",ylim = c(0,max(p5,p6)),xlim = c(0,100),ylab="P(X=x)",xlab="x")
lines(x6,p6,col="red")
legend("topright",legend = c("B(50,0.05)","Poisson(λ=2.5)"),col=c("blue","red"),lwd=2)
cat('The graph shows that the two distributions closely overlap, indicating that 
    for a binomial distribution, as n tends to infinity and p tends to zero, the
    binomial distribution approaches the Poisson distribution with lambda=n*p')

# Binomial approximation to Normal Distribution.
x=0:100; n=100; p=0.5; mu=n*p; sd=sqrt(n*p*(1-p))
p_x=dbinom(x,n,p)
y=0:100
p_y=dnorm(y,mu,sd)
plot(x,p_x,type="l",lwd=2,col="blue",ylim = c(0,max(p_x,p_y)),xlim = c(0,100),ylab="P(X=x)",xlab="x")
lines(y,p_y,col="red")
legend("bottomleft",legend = c("B(100,0.5)","Normal(50,25)"),col=c("blue","red"),lwd=2)
cat('The graph shows that as n tends to infinity,
    the Binomial distribution approaches a normal distribution with mu=n*p, sigma=n*p*(1-p).')
