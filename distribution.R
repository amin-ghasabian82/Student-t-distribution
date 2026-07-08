#1
sample(10:1, size=70, replace=TRUE)

#2
(2*pi)^-0.5
dnorm(0)

dnorm(0) == (2*pi)^-0.5 

#3
attach(mtcars)
data(mtcars)
data1 = mtcars[sample(nrow(mtcars),6,replace = FALSE) , c("mpg","cyl","wt")]

#4
l = 1/4
exp = rexp(n = 15, rate = l)
print(exp)
pdf_at_0_5 = dexp(x = 0.5, rate = l)
p = pexp(q = 1, rate = l, lower.tail = FALSE)
q_75 = qexp(p = 0.75, rate = l)

#5
x = rnorm(30,2,5)
A = matrix(x,6,5)

colMeans(A)
col_sds = apply(A, 2, sd)
col_medians = apply(A, 2, median)
q_0.75 = apply(A, 2, quantile, probs = 0.75)
rowSums(A)

#6
p = c(0.1,0.2,0.3,0.4)
m = c(1,2,3,4)

x = sample(m , 1000 ,TRUE , prob = p)
sum(x == 4) / 1000

#7
x = rnorm(n = 50)
median(x)
quantile(x, probs = 0.25)
quantile(x, probs = 0.75)
quantile(x, probs = seq(0.1, 0.9, by = 0.1))

#8
lambda = 6
x_random = rpois(n = 25, lambda = lambda)
prob_x_4 = dpois(x = 4, lambda = lambda)
prob_3_to_7 = ppois(q = 7, lambda = lambda) - ppois(q = 2, lambda = lambda)
percentile_90 = qpois(p = 0.90, lambda = lambda)

#9
unif_data = runif(n = 150, min = 0, max = 10)
hist(unif_data, prob = TRUE, main = "Histogram of Uniform Data", 
     xlab = "Values", ylab = "Density", col = "lightblue")
curve(dunif(x, min = 0, max = 10), col = "red", lwd = 2, add = TRUE)

#10
shapiro.test(unif_data)

#11
mu = 50
sigma = sqrt(100)
x = pnorm(1) - pnorm(-1)
y = pnorm(60, mean = mu, sd = sigma) - pnorm(40, mean = mu, sd = sigma)

n = rnorm(n = 2000, mean = mu, sd = sigma)

mean(norm_sample > 40 & norm_sample < 60)

#12
curve(dnorm(x, mean = 0, sd = 1), from = -5, to = 5, 
      col = "blue", lwd = 2, ylab = "Density", xlab = "X",
      main = "Comparison of Normal Distributions")

curve(dnorm(x, mean = 0, sd = 2), from = -5, to = 5, 
      col = "red", lwd = 2, add = TRUE)

#13
binom_data = rbinom(n = 1000, size = 15, prob = 0.6)
sample_mean <- mean(binom_data)
sample_var <- var(binom_data)
mean <- 15 * 0.6
var <- 15 * 0.6 * (1 - 0.6)
cat("میانگین نمونه ای:", sample_mean, "| میانگین نظری:", mean, "\n")
cat("واریانس نمونه ای:", sample_var, "| واریانس نظری:", var, "\n")

#14
alpha = 2
beta = 3

gamma_sample = rgamma(n = 30, shape = alpha, scale = beta)
gamma_sample

prob_e_gamma = pgamma(q = 3, shape = alpha, scale = beta, lower.tail = FALSE)

prob_s_gamma = mean(gamma_sample > 3)

error_gamma = abs(prob_e_gamma - prob_s_gamma)

#15
lambda = 1/10

prob_15 = pexp(15, rate = lambda, lower.tail = FALSE)
C = rexp(5000, rate = lambda)
mean(C > 15)

#16
data0 = rchisq(n = 100, df = 8)
shapiro.test(data0)

hist(data0, prob = TRUE,
     xlab = "Values", ylab = "Density", col = "lightgreen", ylim = c(0, 0.12))

curve(dchisq(x, df = 8), col = "blue", lwd = 2, add = TRUE)

#17
n = 10000
coin = matrix(sample(c(0,1), 3*n, replace = TRUE),
              nrow = n)
a = rowSums(coin) >= 1
prob = sum(a) / n
prob


# Statistical Distributions ====




# Creating Random sample from data-set ==================================

### Usage:	sample( x, size, replace=FALSE, prob )

sample(1:10, size=6, replace=TRUE)



#Example 1:
n = 10^5
data = sample(1:6, size=n, replace=TRUE)
length( data[data==6] ) / n	            	# ratio frequency --> Probability

1/6

#Example 2: Take a random Subsample from data.frame
data()
Orange
Orange[33,]
Orange[c(31,33,35),]

subsample = sample(1:nrow(Orange), 6, replace=F) 
subsample




# Creating Random Data from Statistical Distributions ==================================

x = rnorm(10,0,1); x
y = rt(10,5); y
#5 is degree of freedom in t-student distribution


# Random data:  rnorm(n,0,1)
# pdf/pmf:      dnorm(x,0,1)
# cdf:          pnorm(q,0,1, lower.tail = TRUE)
# Quantile:     qnorm(p,0,1, lower.tail = TRUE)


dnorm(1,2,1)      # = f(-1.2) when X~N(2,1)
pnorm(-1.2, 0,1)  # = F(-1.2) when X~N(0,1)


# Examples:
dnorm(0) # f(0)= 1/sqrt(2*pi)

#####################
#####################
#####################

dpois(3, 5)
dpois(c(3,11), 5)
dpois(matrix(1:9,3), 5)



# Histogram ====
x = rnorm(1000)
hist(x)
hist(x,prob=TRUE)

x = rnorm(1000,0,1)
hist(x, prob=TRUE, xlim=c(-3,3))
x = seq(-3,3,length=200)
fx = dnorm(x)
lines(x, fx, col=3, lw=3)








# Exercise 7: Let X has Poisson with mean 4 
#  (A) Give a random sample with size 25 from X, 
#      and Compute the number of elements which are bigger than mean of population 
#  (B) Compute the probability of 4<X<8 (from two way)
#  (C) Estimate the probability of 4<X<8 based on observed random sample in (A) 










x = rpois(25,4)
sum(x>4)

dpois(5,4) + dpois(6,4) + dpois(7,4)  #Or  sum(dpois(5:7,4))
ppois(7,4) - ppois(4,4)

sum(4<x & x<8)/25





# Plot Curve =============


curve(x^2 +1, xlim=c(-3,3), ylim=c(-1,10))

# Exam1: Plot the pdf for the chi-square distribution with 14 degrees of freedom








curve(dchisq(x, 14), xlim=c(0,40), ylim=c(0,1))
curve(pchisq(x, 14), add=TRUE, col=5)







# Exam2: 
dbinom(5, 16, .8)
choose(16,5)*(.8^5)*(.2^11)


# Exam3: The probability of getting at most 2 heads in 16 tosses is:   
dbinom(0,16,.5)+dbinom(1,16,.5)+dbinom(2,16,.5)
# Or equivalently
pbinom(2,16,.5)





# Other Statistical functions =========
x=c(2,3,1,3,1,3,3,0,1,3,1,3,3,0,1)

mean(x)
var(x)
sd(x)
median(x)
quantile(x)
quantile(x, 0.2)
quantile(x, 1:9/10)


# Exercise: (a) Computing Q1 (The 0.25 quantile) of b(n=16,p=.8) distribution.
#           (b) Estimate Q1 (The 0.25 quantile) from the simulated data of b(n=16,p=.8) distribution.
qbinom(0.25,16,.8)               #Theoritical from a dist. 
quantile(rbinom(10,16,.8), .25)#Emperical from a vector


table(x) # Frequency table of x


cor(x,.3*x+2, method="kendall") #For Correlation (cor) and Covariance (cov), 
#           # method = c("pearson", "kendall", "spearman"))


round(1.6666666,2)
round(116.66,0) # Or round(116.66)




# (Chisquare): Simulate  X = Z_1^2+???+Z_df^2 ~ Chi2(df) 
df = 3
n = 1000
X = matrix(rnorm(n*df)^2, nrow=n, ncol=df) #Matrix of sq. normuls  

#Sum the squared normals across each row:
#Method 1:   
y <- rowSums(X)
#Method 2:
y <- apply(X, MARGIN=1, FUN=sum)
head(y, 50)

mean(y)               # Mean of Chi2(df) = df
mean(y^2) - mean(y)^2 # Var of Chi2(df) = 2.df



# Simulation from Distributions:
#_______________________________

# Note (Problems 1 & 2):

Prob <- function (n){
  s = numeric(n)
  x = numeric(n)
  
  for(i in 1:n){
    x1 = rnorm(1)
    x2 = rnorm(1, 3, 1)
    s[i] = 0.5*x1 + 0.5*x2
    
    t = rbinom(n=1, size=1, prob=.5) 
    #or  t = sample(c(0,1), size=1, prob=c(.5,.5))
    if(t==1){ x[i] <- x1 } 
    else{ x[i] <- x2 } 
    #or equivalently:  x[i] = sample(c(x1,x2), size=1, prob=c(.5,.5))
  }
  
  par(mfrow=c(2,2), lwd=2, mar=c(2,2,1.2,1.2))
  hist(s, main="Histogram of S")
  hist(x, col=2, main="Histogram of X")
  plot( density(s), main="Density of S")
  plot( density(x), col=2, main="Mixture Density of X")
  par(mfcol=c(1,1)) #Restart display mode into c(1,1)
}

Prob(3000)



# ---------------------
# (Mixture of Normal & Uniform distributions)

n <- 5*365
weights <- c(0.6, 0.4)
mixture <- numeric(n)

for(i in 1:n) {
  x1 = runif(1, 0,10)
  x2 = rnorm(1, 7, 1)
  mixture[i] = sample(c(x1,x2), size=1, prob=weights)
}

hist(mixture, breaks=50, prob=TRUE)
curve( 0.6*dunif(x, 0,10) + 0.4*dnorm(x,7,1), add=TRUE, col=2, lwd=2)




# (Mixture of three Normal distributions)

n <- 20000
weights <- c(0.3, 0.4, 0.3)

components <- sample(1:3, size=n, replace=TRUE, prob=weights)
means <- c(-3, 0, 4)
sds <- c(1, 0.8, 1.5)

mixture <- rnorm(n, mean=means[components], sd=sds[components])
hist(mixture, breaks=50, prob=TRUE)
curve( weights[1] * dnorm(x, means[1], sds[1]) + 
weights[2] * dnorm(x, means[2], sds[2]) + 
weights[3] * dnorm(x, means[3], sds[3]), add=TRUE, col=2, lwd=2)
