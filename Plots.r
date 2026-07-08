x = rnorm(1000, 8, .25)
pie(table(x))


pie.sales = c(0.12, 0.3, 0.26, 0.16, 0.04, 0.12) # r of f
names(pie.sales) = c("Blueberry", "Cherry", "Apple",
          "Special Cream", "Other", "Vanilla Cream")
pie.sales
sum(pie.sales)
pie(pie.sales, col=c(6,2,3,7,8,"white"), clockwise=TRUE)


barplot(table(x))
barplot(table(x), col = rainbow(30)) #Change rainbow Number
barplot(table(x), space=1.5, col=rainbow(10))

boxplot(rchisq(100, 5))

M = matrix(rnorm(200),nrow=20)
boxplot(M, col=rainbow(45))
rug(M, side=2) #side=1(bottom) or 3(top)... 

legend(5, -2, c("Text 1", "Text 2"), fill=c(2, "green"), bty="n")# bty="n", i.e. Box-type=None



G = data.frame( num = c( rnorm(25), rnorm(15,2,1), rnorm(15,-1,1)  ),
                group = c( rep(1,25), rep(2,15), rep(3,15) ) )
head(G)
tail(G)
boxplot( G$num ~ G$group )


x = rchisq(200, 5)
hist(x, freq = F )
hist(x, freq = FALSE, nclass=30, ylim=c(0, 0.18))
curve(dchisq(x, df=5), col=2, lty=2, lwd=2, add=TRUE)
rug(x)

hist(x, breaks=c(0,2,5,10,12,30))

qqplot(x, qchisq(ppoints(x), df = 5))
abline(a=0, b=1, col=2, lty=2) #For line y=a+bx


qqplot(rt(200, 30), rnorm(100), col=4)
abline(a=0, b=1, col=2, lty=2)




curve(x^2 ,-2, 2)
abline(v=0)
abline(h=2, col=3, lty=4)
abline(a=0,b=1) #For line y=a+bx

curve(sin(t), -2*pi, 2*pi, xname = "t") #Note: Not sin(x) 


plot(sin, -pi, 2*pi) #Note: Not sin(x)  
plot(qnorm) # default range c(0, 1)
abline(h=0, v= 0:2/2, lty=3, col="red")

# (2)  plot(x, y , type, ...) 
plot(1:5, c(2,3,0,-1,5), type='b')
plot(0:9, dbinom(0:9,9,0.5), type='b') #Discrete Dist. Plot

# (3)  plot(table(Data), type, ...)  Plot of Ferequency Table
plot(table(rpois(100, 5)), type="o", col="red", main="rpois(100, 5)")

# (4)  plot( y~x , type, ...)  #2-dimentional Plot
plot(cars)
head(cars)
plot(cars$dist ~ cars$speed)
plot(cars$speed ~ cars$dist)
rug(side=1, jitter(cars$dist, 10)) #For adding one-dimentional scatter plots
rug(side=2, jitter(cars$speed, 5))


segments(20,10, 60,20) # Must drown on a figure
arrows(20+5,10, 60+5,20) 

# lines( x's vector , y's vector )
lines( c(10,20,100), c(15,20,10),col=3,lwd=3 ) # add 2 line into a chart




a=c(5,7,6)
b=c(1,4,0)
outer(a,b,'+')		#Outer of a 2-dimentional function
outer(a,b,'*')

x = y = seq(-10, 10, length= 30)
f = function(x, y) { x^2+y^2 }
z = outer(x, y, f)  # outer(X,Y,FUN) produce a Matrix with elements: FUN(X[i], Y[j])
persp(x, y, z, theta=30, phi=30, ticktype="detailed")

contour(x, y, z)  


y = x = seq(-10, 10, length=30)
f <- function(x, y) { 
     r <- sqrt(x^2+y^2)
     10*sin(r)/r 
     } 
z <- outer(x, y, f)
class(z); dim(z)
persp(x, y, z, theta=30, phi=30, expand=0.5, col="lightblue", ticktype="detailed")


par(mfcol=c(3,2))    #Six graphs per page
for(i in 0:5)
   curve(x^i, -2, 2, col=i+1)
par(mfcol=c(1,1))    #Reset display


#--------------------

a = 7
b = 14
n = 10000
u = runif(n)
x = (b-a)*u + a
hist(x, prob=T)

#---------------------
a = 3
b = 2
n <- 200
u <- rgamma(n, shape=a, scale=1)   #Gamma parameters in R: shape=alpha, scale=beta, rate=1/beta 
v <- rgamma(n, shape=b, scale=1)

x <- u/(u+v)

q <- qbeta(ppoints(n), a, b) # "ppoints" generate an ordered sequence of probability points on (0,1) 
qqplot(q, x, cex=0.6, xlab="Quantiles of Beta(3, 2)", ylab="Quantiles of distribution of X=U/(U+V)") 
abline(0, 1, col=2)    # For line y=a+bx; Also check  abline(h=.2, v=.5) 

#-----------------------------

# Simulate  T = Z/(V/df)^0.5 ~ t(n), where Z~N(0,1) & V~ChiSq(df) are independent 
df = 6
n = 1000
z = rnorm(n)
v = rchisq(n, df)
t = z / sqrt(v/df)
par(lwd=2)
hist(t, prob=TRUE, nclass=40)
curve(dt(x,df), col=2, add=T)

q <- qt(ppoints(n), df)
qqplot(q, t, cex=0.6, xlab="Quantiles of t(df)", ylab="Quantiles of distribution of T=Z/sqrt(V/df)")
abline(0, 1, col=2) # Also check  abline(h=.2, v=.5)

ks.test(t, "pt", df) # Kolmogorov-Smirnov test
par(lwd=1)
plot(ecdf(t))
curve(pt(x,df),add=TRUE,col=2)

hist( t )
hist(rt(n, df), add=T, col=5)


# Ex
rPOIS=function(n,lambda){
  pois=c()
  U=c()
  while( length(pois)<n )
  {
    u=runif(1)
    U=c(U,u)
    if (prod(U)<exp(-lambda))
    {
      pois=c(pois,(length(U)-1))
      U=c()                           #For new Poisson data, reset U vector.
    }
  }
  pois
}

lambda = 5
n = 10000
y=rPOIS(n,lambda)
barplot(table(y), prob=T)

x=1:max(y)
plot(x, dpois(x,5),col=2)
hist(y, prob=T, add=T)

qqplot(y, qpois(ppoints(y),lambda))
abline(0, 1, col=2) # Also check  abline(h=.2, v=.5)











data0 = read.csv("C:/Users/Sazgar/Downloads/Carseats_638488253722333358.csv",
                 stringsAsFactors = T, header = T)
attach(data0)

library(ggplot2)

#------------------------1------------------------#

ggplot(data0, aes(x=Sales)) +
  geom_histogram( binwidth=0.69, fill="10", color="#e9e") +
  ggtitle("sales number") +
  theme(
    plot.title = element_text(size=24)
  )

#------------------------2------------------------#


ggplot(data0, aes(ShelveLoc, Price),maintainer(Price)) + 
  geom_bar(stat = "identity",color="green" )


#------------------------3------------------------#



ggplot(data0, aes(ShelveLoc, Income),maintainer(Income)) + 
  geom_bar(stat = "identity",color="#e9e" )


#------------------------4------------------------#

ggplot(data0, aes(ShelveLoc, Sales),maintainer(Sales)) + 
  geom_bar(stat = "identity",color="brown" )

#------------------------5------------------------#


hist(Population,  main="HISTOGRAMS of POPULATION" , breaks=60, col=rgb(0.6,0.2,0.9,0.8) ,
     xlab="The Population" ,
     ylab="count")


#------------------------6------------------------#

hist(CompPrice, breaks = 20 ,
     include.lowest = TRUE,
     density = NULL, angle = 45,
     main = paste("HISTOGRAMS OF COMPPRICE"),
     plot = TRUE, labels = FALSE,
     nclass = NULL, warn.unused = TRUE)

#------------------------7------------------------#

plot( Education, Price, main = "population relative to income",
      xlab = "Population" ,ylab = "Income" ,
      pch = 5 ,cex = 0.85 )
#------------------------8------------------------#

A = 25:80
barplot(table(Age) ,xlab = "Age" ,ylab = "number",
        main = "Ages",border = "#FF0" ,names.arg = A ,
        col = "pink")

#------------------------9------------------------#


par(mfrow = c(1,2))
barplot(table(Urban) ,col = "lightblue" ,border = "purple" ,names.arg = c( "Yes", "No"),main = "URBAN" )
barplot(table(US) ,col = "red" ,border = "blue" ,names.arg = c( "Yes", "No") ,main = "US" )

#------------------------10------------------------#

percent = round(100*table(ShelveLoc)/sum(table(ShelveLoc)),1)
pie(x = table(ShelveLoc) ,labels = paste(percent , " %") ,
    main = "shelveloc pie chart" ,
    col = c("purple","brown","pink"),
    border = "black")
legend("topright" ,labels ,fill = c("purple","brown","pink") )



