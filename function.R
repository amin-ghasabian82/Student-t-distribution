#  1
MM = function(n) {
  matrix(rnorm(n * 3, mean = 0, sd = 1), nrow = n, ncol = 3)
}

n_values = c(5, 10, 100, 200)

for (n in n_values) {
  M = MM(n)
  row_means = numeric(n)
  for (i in 1:n) {
    row_means[i] = mean(M[i, ])
  }
  


  }



# 2
mat2 = matrix(runif(100, min = 0, max = 1), nrow = 10, ncol = 10)


f2 = mat2
f2[f2 > 0.75] = 1
f2[f2 < 0.25] = 0

num_ones = sum(f2 == 1)
num_zeros = sum(f2 == 0)



# 3
a1 = (1:15) * DescTools::Lcm(12, DescTools::Lcm(25, 48)) 
a2 = (1:15) * (48 * 25 / gcd <- function(a,b) if(b==0) a else gcd(b, a%%b))(48*25, 12)
a3 = (1:15) * 1200


# 4
sim_medians = numeric(1000)

for (i in 1:1000) {
  sample_data = rchisq(6, df = 3)
  sim_medians[i] = median(sample_data)
}

mean(sim_medians)


#5

sample_means = numeric(1000)

for (i in 1:1000) {
  sample_data = rexp(8, rate = 14)
  sample_means[i] = mean(sample_data)
}


hist(sample_means, col = "lightblue")


# 6
n_fact = 5 
factorial_res = 1
for (i in 1:n_fact) {
  factorial_res = factorial_res * i
}


num_while = 1
while (num_while^2 <= 1000) {
  num_while = num_while + 1
}




# 7
heights = c(25, 32, 18, 40, 28, 35)

total_height = 0
for (h in heights) {
  total_height = total_height + h
}
mean_height = total_height / length(heights)



for (i in 1:length(heights)) {
  if (heights[i] > mean_height) {
  }
}



for (i in 1:length(heights)) {
  if (heights[i] < 20) {
  }
}



predicted_heights = numeric(length(heights))
for (i in 1:length(heights)) {
  predicted_heights[i] <- heights[i] * 1.2
}



# 8
volume = 100
seconds = 0


while (volume <= 1000) {
  seconds = seconds + 1
  volume = volume + (0.20 * volume)
  }



# 9
capital = 10
years = 0           

while (capital < 50) {
  capital = capital + (capital * 0.20)
  years = years + 1
  print(paste("سال", years, ": سرمایه =", round(capital, 2), "میلیون تومان"))
}


while (capital < 50) {
  capital <- capital + (capital * 0.20)
  years <- years + 1
  

  if (years > 3) {
    capital <- capital + 5
  }
  


# 10
temp = c(22, 26, 19, 30, 24, 28, 32, 15, 25, 27, 21, 23, 29, 31, 20,
                  26, 24, 28, 18, 25, 33, 22, 27, 20, 29, 24, 26, 17, 25, 28)

st_a = ifelse(temp > 25, "Warm", "Cool")
print(st_a)

st_b = ifelse(temp >= 20 & temp <= 30, "Optimal", "Suboptimal")
print(st_b)




# 11
n = 10
fib_sequence = c(1, 1)
for (i in 3:n) {
  fib_sequence[i] = fib_sequence[i-1] + fib_sequence[i-2]
}

m = 100
fib_m = c(1, 1)

while (TRUE) {
  next_fib = fib_m[length(fib_m)] + fib_m[length(fib_m) - 1]
  if (next_fib >= m) {
    break
  }
  fib_m = c(fib_m, next_fib)
}


# 12
n = 100
S = 0

for (i in 1:n) {
  S = S + (1 / i)
}



# 13
d = replicate(1000, sample(1:6, size = 1))
table(d)


# 14
e = 1
t = 1  
i = 1
p = 0.00001

while (t > p) {
  t = t / i 
  e = e + t
  i = i + 1
}


# 15
M = matrix(0, nrow = 4, ncol = 4)

for (i in 1:4) {
  for (j in 1:4) {
    if (i == j) {
      M[i, j] <- 1
    }
  }
}



# 16
pi_four = 0
sign = 1           
denominator = 1
term = 1

while (term >= 0.0001) {
  term <- 1 / denominator 
  pi_four <- pi_four + sign * term   
  
  sign <- -sign                      
  denominator <- denominator + 2

  }

pi_approx <- pi_four * 4

# 17 

n = 365 * 12
C = sample(1:2, n, replace = TRUE, prob = c(0.6, 0.4))

temp = ifelse(C == 1, 
              runif(n, 0, 10),rnorm(n, 7, 1))


hist(temp, breaks = 30, probability = TRUE, col = "lightblue",
     xlab = "Temp(C)", ylab = "Density")

PDF = function(x) {
  0.6 * dunif(x, 0, 10) + 0.4 * dnorm(x, 7, 1)
}

curve(PDF, add = TRUE, col = "red", lwd = 2)


# 18

n = 1000
a = 0
b = pi

f = function(x) { x^2 * sin(x) }
A = integrate(f, lower = 0, upper = pi)
print(A)

x = runif(n, a, b)
f_x = f(x)
M = (b - a) * mean(f_x)

print(M)

# _______________________________



# ______________________________________________
# --- Conditional Structures (if & ifelse) -----

k=0
if (k==0) print("Yes") else print("No")

ifelse(k>=2, k <- k+1, k <- k+2)

# -----------------:
x=rnorm(5)
log(x) # Warning: x must be bigger than zero

log( ifelse(x>0,x,NA) )
na.omit( log( ifelse(x>0,x,NA) ) )




# _______________________________________________________

x=rpois(10, 3)
x
for(i in 1:10) {print(x[i])}

for(i in 2:10) {print( x[i]-x[i-1] )}


# Exam: Comparison of t and Standard Normal Distributions ------

curve(dnorm(x,0,1) ,-4, 4 ,lty=1,lwd=3, col=2, ylim=c(0,.4))

df <- c(1, 3, 8, 30)
col <- c("gray40", "gray50", "gray60", "gray70")

for (i in 1:4){
  curve(dt(x,df[i]) ,-4, 4 ,lty=i,lwd=i, col=col[i], add=TRUE)
}

# Exam: Tranahde M ----
nrow=8
ncol=8

x=runif(nrow*ncol, 0, 1)
M=matrix( round(x,2), nrow, ncol)
M

t(M)

t.M = matrix(NA, nrow, ncol)
for (i in 1:nrow) 
{
  for (j in 1:ncol) 
  {
    t.M[j,i]=M[i,j]
  }
}
M
t.M

t.M[1,3] == M[3,1]
t(M) == t.M


# --- while structure -----------
# while(condition) {do ; countor} 

x=1
while(x<5) { x=x+1; if(x==3) next; print(x) }



# ===============================
# --- rep & Replicate structure -----------
# rep(x, times, each) 

rep(1:3, times=3, each=2)
rep(1:3, 3)




replicate( 10, expr={ mean(sample(1:30, 6, rep=T)) } )

M = replicate( 10, expr={ sample(1:30, 6, rep=T) } )
M
class(M)

A = replicate( 10, expr={ matrix(sample(1:30, 6, rep=T),3) } )
A
class(A)
dim(A)


hist(replicate(1000, expr={mean(rnorm(10,3,10))}))



# Simulate  X ~ B(n=10, p=0.25)

BINOM = function(size, p, n) {
  Bin = numeric(size)
  for(i in 1:size){
    u = runif(n)
    Ber = (u >= 1-p)  # Raveshe Tabdile Varun
    Bin[i] = sum(Ber)
  }
  return(Bin)
}

BINOM(size=25, p=.25, n=10)

x = BINOM(size=10000, p=.25, n=10)
table(x) 
barplot(table(x))
lattice::barchart( table(x), col=2 )











# 1 
f1 = function(x) {
  count = 0
  while (x >= 0.01) {
    x = x / 2
    count = count + 1
  }
  return(count)
}

# 2
f2 = function(R) {
  p = 2 * pi * R
  s = pi * R^2
  res = list(perimeters = p, areas = s)
  return(res)
}

# 3
f3 = function(x) {
  col_sum_sq = colSums(x^2)
  max_val = max(col_sum_sq)
  max_idx = which.max(col_sum_sq)
  
  return(list(sums = col_sum_sq, max_value = max_val, max_index = max_idx))
}

# 4
f4 = function(size, n, p) {
  res = numeric(size)
  for (i in 1:size) {
    sim = sample(c(1, 0), size = n, replace = TRUE, prob = c(p, 1 - p))
    res[i] = sum(sim)
  }
  return(res)
}

# 5
f5 = function(x) {
  n = length(x)
  m = sum(x) / n
  v = sum((x - m)^2) / (n - 1)
  return(v)
}

x = c(2, 4, 6, 8, 10)
f5(x)

# 6
f6 = function(a, b, c) {
  delta = b^2 - 4 * a * c
  if (delta > 0) {
    x1 = (-b + sqrt(delta)) / (2 * a)
    x2 = (-b - sqrt(delta)) / (2 * a)
    return(c(x1, x2))
  } else if (delta == 0) {
    x1 = -b / (2 * a)
    return(x1)
  } else {
    return("ریشه حقیقی ندارد")
  }
}

# 7
f7 = function(x) {
  if (all(x == t(x))) {
    return("متقارن است")
  } else {
    return("متقارن نیست")
  }
}

A = matrix(c(1, 2, 3, 2, 4, 5, 3, 5, 6), nrow = 3, byrow = TRUE)
f7(A)

# 8
f8 = function(x, y) {
  n = length(x)
  mx = sum(x) / n
  my = sum(y) / n
  num = sum((x - mx) * (y - my))
  den = sqrt(sum((x - mx)^2) * sum((y - my)^2))
  return(num / den)
}

# 9
# a
is_prime = function(n) {
  if (n <= 1) return(FALSE)
  if (n == 2) return(TRUE)
  i = 2
  while (i <= sqrt(n)) {
    if (n %% i == 0) return(FALSE)
    i = i + 1
  }
  return(TRUE)
}

# b
is_prime_vec = Vectorize(is_prime)
nums = 1:100
primes_100 = nums[is_prime_vec(nums)]
print(primes_100)

# 10
f10 = function(x, a) {
  elements = x[x > a]
  count = length(elements)
  return(list(elements = elements, count = count))
}

# 11
fact = function(n) {
  if (n == 0) return(1)
  return(prod(1:n))
}

a = Vectorize(fact)
n = c(1, 3, 5, 7, 10)
a(n)

# 12
f12 = function(x, na.rm = FALSE) {
  if (na.rm) {
    x = x[!is.na(x)]
  }
  n = length(x)
  m = sum(x) / n
  v = sum((x - m)^2) / (n - 1)
  return(sqrt(v))
}

y = c(18, NA, 13, NA, 15, 12, NA, 10)
f12(y, na.rm = TRUE)
f12(y, na.rm = FALSE)

# 13
f13 = function(a, b, c) {
  if ((a + b > c) && (a + c > b) && (b + c > a)) {
    if (a == b && b == c) {
      return("مثلث متساوی‌الاضلاع")
    } else if (a == b || b == c || a == c) {
      return("مثلث متساوی‌الساقین")
    } else {
      return("مثلث مختلف‌الاضلاع")
    }
  } else {
    return("نمی‌توانند مثلث تشکیل دهند")
  }
}

# 14
f14 = function(n) {
  if (n == 1) return(0)
  if (n == 2) return(c(0, 1))
  
  fib = numeric(n)
  fib[1] = 0
  fib[2] = 1
  for (i in 3:n) {
    fib[i] = fib[i-1] + fib[i-2]
  }
  return(fib)
}

f14(15)

# 15
f15 = function(x) {
  r_sums = rowSums(x)
  c_sums = colSums(x)
  return(list(row_sums = r_sums, col_sums = c_sums))
}

B = matrix(1:9, nrow = 3, byrow = TRUE)
f15(B)

# 16
f16 = function(x) {
  res = numeric(0)
  i = 1
  while (i <= length(x)) {
    if (x[i] %% 3 == 0) {
      res = c(res, x[i])
    }
    i = i + 1
  }
  return(res)
}


