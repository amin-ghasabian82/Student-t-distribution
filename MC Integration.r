# ______________________________________
# Monte Carlo Integration --------------
# --------------------------------------

# (Simple Monte Carlo estimator)

n = 100
u = runif(n)
theta.hat1 = mean(exp(-u))
theta.hat1
1 - exp(-1) # = theta1


u = runif(n=1000, min=2, max=4)
theta.hat2 = (4-2) * mean(exp(-u))
theta.hat2
exp(-2) - exp(-4) # = theta2


u = runif(10000, -2, 3)
g = exp( -u^2 / 2 )
theta.hat3 = (3-(-2)) * mean(g)
theta.hat3
sqrt(2*pi) * (pnorm(3) - pnorm(-2)) # = theta3


# --------------------------------------
# [T, 174]

curve( exp(-x)*sin(x^2) , 0 , 6 )

integrate( function(x) exp(-x)*sin(x^2) , 0 , Inf ) #Exact value

# method 1:
n = 100
u = runif(n)
mean( (1/u^2) * exp(-(1/u -1)) * sin((1/u -1)^2) )

# method 2:
x = rexp(n, 1)
mean( sin(x^2) )



# --------------------------------------
# [Rizzo, 121-124]

# Estimate F(2) by simulation


Fi = pnorm(2); Fi

# method 1: 
x = 2
n = 10000
u = runif(n, 0, x)
fi = function(z) exp(-z^2/2) / sqrt(2*pi)
fi(1) == dnorm(1)          #Only for check
Fi.hat1 = 0.5 + x * mean(fi(u)) 
Fi.hat1


# method 2: 
u = runif(n, 0, 1/x)
Fi.hat2 = 1-( (1/x) * mean( fi(1/u) / u^2 ) )
Fi.hat2



# method 3: 
n = 10000
z = rnorm(n)
g = (z < x)        #A vector from T or F (will be change to Indicator functions in next line)
Fi.hat3 = mean(g); Fi.hat3

rbind(Fi, Fi.hat1, Fi.hat2, Fi.hat3)





# --------------------------------------
#(new):

I1 = integrate( function(x) exp(-x^2) , 0 , 2 ); I1
x = runif(10^5, 0,2)
I1.hat = 2* mean( exp(-x^2) ); I1.hat


I2 = integrate( function(x) exp(-2*x) , 0 , Inf ); I2
x = rexp(10^5, 1)
I2.hat = mean( exp(-x) ); I2.hat


I3 = integrate( function(x) 1/(1+x^2) , 0 , Inf ); I3
x = rexp(10^5, 1)
I3.hat = mean( 1/( (1+x^2)*exp(-x) ) ); I3.hat
#or equivalently:
x = rexp(10^7, 2)
I3.hat2 = mean( 1/( (1+x^2)*2*exp(-2*x) ) ); I3.hat2


I4 = integrate( function(x) x^3 * exp(-x^2) , -Inf , Inf ); I4
x = rnorm(10^5)
I4.hat = mean( x^3 * exp(-x^2) / dnorm(x) ); I4.hat



# --------------------------------------
# [T, 174]
# a) 
n = 5
k = 2
g = c()
U = matrix( runif(k*n), nrow=k)
U
for(i in 1:n)
  g[i] = exp( ( sum(U[,i]) )^2 )	#sum(U[,i])=U[1,i]+U[2,i] 
g
mean(g)

# b) ---- 
n = 10^4
k = 2
g = c()
for(i in 1:n){
  u1 = runif(1, 2, 3)
  u2 = runif(1, -3, 0)
  g[i] = exp( (u1+u2)^2 )
 }
v = (3-2)*(0-(-3))
v * mean(g)

# -------------------------------------------------------
# Computing Pi=3.14 ------- [Fayyaz, p 235][Torabi, p 177]

Pi = function(n){
 data = runif(2*n, -1, 1)
 M = matrix(data, nrow=2, ncol=n)
 I = as.integer( M[1,]^2 + M[2,]^2 <= 1^2 )
 Pi.hat = 4 * mean(I)

 plot(x=NULL, xlim=c(-1.2,1.2), ylim=c(-1.2,1.2))
 symbols(0,0, square=2, inches=FALSE, bg="gray60", add=T)
 symbols(0,0, circle=1, inches=FALSE, bg="gray80", add=T)
 points(M[1,], M[2,], col=2*(M[1,]^2+M[2,]^2>1)+3*(M[1,]^2+M[2,]^2<=1), pch=16, cex=.8)
 
 return(Pi.hat)
}

Pi(10)
Pi(100)
Pi(10000)


# --------------------------------------
#  P(X_(2)=4)=?
# a) Theoretical solution:

# Rewriting factorial(x) Function: Factorial of a Number for a non-negative integer  
Factorial <- function(N){
    if(N==0) return(1)
    else return(N*Factorial(N-1))
}
# Function: Combination for a positive integer N and an integer ks.t. k >= 0 and k < N
Combination <- function(N,k){
    return( Factorial(N) / (Factorial(N-k)*Factorial(k)) )
}

Prob = Combination(3,1)*Combination(1,1)*Combination(5,2) / Combination(9,4) 
Prob

# A better method: using "choose" function
choose(3,1)*choose(1,1)*choose(5,2) / choose(9,4) 


# b) Simulation: ------
n = 10000
I = numeric(n)
for(i in 1:n){
 sorted.sample = sort(sample(1:9, size=4, rep=F))
 I[i] = (sorted.sample[2] == 4) 
 }
Prob.hat = mean(I)
Prob.hat


#Another method by replicate:
mean( replicate( 10^4, exp={ sort(sample(1:9, size=4, rep=F))[2] == 4 } ) )


# --------------------------------------
# P( x^2 -12x +35 > 0 )=?
# a) Theoretical solution:
curve( x^2 -12*x +35 , xlim=c(2,10), col=2)
abline(h=0, lty=3)
abline(v=c(5,7), lty=3)


# b) Simulation: ------
n = 10000
x = runif(n, 2, 10)
Prob.hat = mean( x^2 -12*x +35 > 0 )
Prob.hat


# c) ----------
# P[ X^7 -3*X^6 +2*X^2 -10^6 >0 ]=?
n = 10^6
x = runif(n, 2, 10)
Prob2.hat = mean( x^7 -3*x^6 +2*x^2 -10^6 > 0 )
Prob2.hat


# P[ X^7 -3*X^6 +2*X^2 +50 >0 ]=?,  s.t. X~N(0,1)
x = rnorm(n)
Prob3.hat = mean( x^7 -3*x^6 +2*x^2 +50 > 0 )
Prob3.hat


# P[ Y > E(Y) ]=?,  s.t.  Y = 3*X^5 +12*X^2,  X~N(0,1)
n = 10^7
x = rnorm(n)
y = 3*x^5 +12*x^2
E.Y.hat = mean( y );  E.Y.hat
Prob4.hat = mean( y > E.Y.hat )
Prob4.hat




# --------------------------------------
# Let X1,X2 ~ N(0,1);  E( |X1-X2| ) = ? 

n = 5000
X = matrix( rnorm(2*n), nrow=2 )
X
g = numeric(n)
for(i in 1:n)
   g[i] = abs( X[1,i]-X[2,i] )
mean(g)     # Estimated value
2/sqrt(pi)  # Theoritical value



# --------------------------------------------------------
#Conditional probability based on order statistics
#         X1,...,X9 are from Chisquar with df 

df = 5
n = 9
m = 10^4
M = matrix( rchisq(m*n, df), ncol=n)

M = cbind(M, matrix(NA, nrow=m, ncol=3) ); M
colnames(M) = c(1:n, 'X(1)', 'X(2)', 'X(9)')

for(i in 1:m){
  M[i,10] <- min( M[i,1:n] )
  M[i,11] <- sort( M[i,1:n] )[2]
  M[i,12] <- max( M[i,1:n] )
}

#First solution (from Formula 2):
p_down = mean(  M[ ,'X(1)'] + M[ ,'X(9)'] <= 10  ); p_down

p_up = mean(  M[ ,'X(2)'] > 2.25   &
              M[ ,'X(1)'] + M[ ,'X(9)'] <= 10  ); p_up

p_up / p_down


#Second solution (from Formula 1):
under.cond = c()  #A sub-vector from X(2)'s which satisfy in conditional Event

for(i in 1:m)
  if(  M[i,'X(1)'] + M[i,'X(9)'] <= 10  )  
      under.cond = c( under.cond, M[i,'X(2)'] )

under.cond
mean( under.cond > 2.25 )  


# Or equivalently:
cond = which(M[,'X(1)'] + M[,'X(9)'] <= 10)
mean(  M[cond,'X(2)'] > 2.25  )



