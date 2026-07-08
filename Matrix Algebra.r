# ======== Matrix Algebra =======
t = seq(7, 99, by=4 ); t
length(t)
sum( sqrt(t) )
prod( t[1:5] )

t[ which( t<50 ) ]
#Or equivalently:
t[t<50]

sum( t[ 15<=t & t<50 ] )


#================================

12 %% 4    #Baghimande
9 %/% 4   #Khareje Ghesmat
t[t %% 7 == 0]

sum( t %% 7 == 0 )     #Or, length(t[t %% 7 == 0])
t
sum( t[t %% 7 == 0] )


# =======Introducing Matrix ====================
x = 1:6
x
matrix(x, nrow=2, ncol=3, byrow=TRUE)
matrix(x, nrow=2, ncol=3, byrow=FALSE) #Defalt: byrow=FALSE

matrix(x, 2, 3)
X = matrix(1:6, 2); X

colnames(X) = c("Col1", "Col2", "Col3")  #Changing col/row names
rownames(X) = c("Row1", "Row2")  #Changing col/row names
X
X["Row2",]   #Or  X[2,]


# Matrix Multiplication
x <- diag( 3:1 ) ; x  # Diagunal matrix (Ghotri)
y = matrix(1:6,2,3) ; y
y %*% x
y %*% y  # Are Not Productable
y * y    



# Combining vectors & Matrices ===
x = cbind(c(1,4,3), c(5,8,9), c(0,0,0)); x  #Consider elements as Colume 
y = rbind(c(1,4,3), c(5,8,9), c(0,0,0)); y  #Consider elements as Row 
z = rbind(x,y); z
z = cbind(x,y); z



# Matrix Dimension ===
M = matrix(c(1,5,8,9,4,0), 2); M
dim(M)
as.vector(M)
is.vector(M)
is.vector(as.vector(M))


# Matrix transpose (taranahade) ===
x; t(x)



# Determinant & Inversion of a square Matrix (Determinan & Varun Matrice Morabe) ===
M = matrix(c(8,9,4,0), 2);  M
det(M)
solve(M)
M %*% solve(M) 

# Working on Col and Row -------------
A = matrix(1:4,2);A
apply(A, 1, sum) # For a matrix, 1 indicates rows, 2 indicates columns
apply(A, 2, mean)


# 'diag' function:
I = diag(4); I   # diag(Number)= Identity Matrix (Matrice Hamani)

diag(1:4)        # diag(Vector)= Diagunal Matrix (Matrice Ghotri)
diag(M)          # diag(Matrix)= The vector of Ghotre Asli


# ======= Array (an extention on matrix) ============
A = array(1:12, dim=c(2,3,2)); A
A[,,1]
A[2,2,2]

B = array(1:8, dim=c(2,2,2)); B
apply(B, 1, sum)
apply(B, 2, sum)
apply(B, 3, sum)	    #For each layyer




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


