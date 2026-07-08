n <- 1000            
dfs <- 1:30          
xlim <- c(-5, 5)
ylim <- c(0, 0.42)

t_col <- "red"
norm_col <- "blue"

samples_mat <- matrix(NA_real_, nrow = length(dfs), ncol = n,
                      dimnames = list(paste0("df", dfs), NULL))

for (i in seq_along(dfs)) {
  df <- dfs[i]
  samples_mat[i, ] <- rt(n, df)
  message(sprintf("df = %2d: = %s",
                  df, paste(format(head(samples_mat[i, ]), digits = 4), collapse = ", ")))
}

curve(dt(x, dfs[1]), from = xlim[1], to = xlim[2],
      xlab = "x", ylab = "Density",
      main = "چگالی توزیع t (df=1:30) و نرمال استاندارد",
      col = t_col, lwd = 1, ylim = ylim)

for (df in dfs[-1]) {
  curve(dt(x, df), from = xlim[1], to = xlim[2], add = TRUE, col = t_col, lwd = 1)
}

curve(dnorm(x, 0, 1), from = xlim[1], to = xlim[2], add = TRUE,
      col = norm_col, lwd = 2, lty = "dashed")

legend("topright",
       legend = c("t distributions (df = 1:30)", "Normal(0,1)"),
       col = c(t_col, norm_col),
       lwd = c(1, 2),
       lty = c("solid", "dashed"),
       cex = 0.6,
       bg = "white")





curve(dnorm(x), from = -4, to = 4, ylim = c(0, 0.4), 
      ylab = "چگالی", xlab = "x", 
      main = "مقایسه‌ی توزیع‌های t و نرمال",
      col = "red", lwd = 2)

library(RColorBrewer)
colors <- colorRampPalette(c("lightblue", "darkblue"))(30)

for (df in 1:30) {
  curve(dt(x, df = df), from = -4, to = 4, add = TRUE, col = colors[df])
}

legend("topright", 
       legend = c("توزیع نرمال (0,1)", "توزیع t (درجه آزادی 1 تا 30)"),
       col = c("red", colors[15]),
       lty = 1, lwd = 2, bty = "n",cex = 0.7 )




t_prob <- numeric(100)
for (i in 1:100) {
  t_prob[i] = pt(1.96, i)
}

plot(t_prob,type = "line",col = "darkblue",xlab = "درجه آزادی"  )
abline(0,100,pnorm(1.96),col = "red")



#   PDF t  مقایسه نرمال و 


x <- seq(-4, 4, length = 1000)

plot(x, dnorm(x),main = "مقایسه Pdf t توزیع نرمال با ",
     type = "l",
     lwd = 2,
     col = "black",
     ylab = "PDF",
     xlab = "x",
     ylim = c(0, 0.45))

lines(x, dt(x, df = 1), col = "red",   lwd = 2)
lines(x, dt(x, df = 3), col = "blue",  lwd = 2)
lines(x, dt(x, df = 10), col = "green", lwd = 2)

legend("topright",
       legend = c("Normal(0,1)", "t(df=1)", "t(df=3)", "t(df=10)"),
       col = c("black", "red", "blue", "green"),
       lwd = 2,
       cex = 0.8)



# و مشخص کردن احتمال 0.97 CDF  t مقایسه نرمال و

x <- seq(-4, 4, length = 1000)

plot(x, pnorm(x),main = "نمودار Cdf",
     type = "l",
     lwd = 2,
     col = "black",
     ylab = "CDF",
     xlab = "x")

q <- qnorm(0.97)

abline(v = q, col = "red", lty = 2)
abline(h = 0.97, col = "blue", lty = 2)

text(q, 0.1, round(q, 2), pos = 4)



#  CDF  t مقایسه نرمال و

plot(x, pnorm(x),main = "مقایسه Cdf t نرمال با",
     type = "l",
     lwd = 2,
     col = "black",
     ylab = "CDF",
     xlab = "x",
     ylim = c(0,1))

lines(x, pt(x, df = 1), col = "red",   lwd = 2)
lines(x, pt(x, df = 3), col = "blue",  lwd = 2)
lines(x, pt(x, df = 10), col = "green", lwd = 2)

legend("bottomright",
       legend = c("Normal(0,1)", "t(df=1)", "t(df=3)", "t(df=10)"),
       col = c("black", "red", "blue", "green"),
       lwd = 2,
       cex = 0.8)


#    1-cdf درحالت t مقایسه نرمال و

x <- seq(-4, 4, length = 1000)

plot(x, 1 - pnorm(x),main = " درحالت معکوسt مقایسه نرمال و " ,
     type = "l",
     lwd = 2,
     col = "black",
     ylab = "1 - CDF",
     xlab = "x",
     ylim = c(0,1))

lines(x, 1 - pt(x, df = 1),  col = "red",   lwd = 2)
lines(x, 1 - pt(x, df = 3),  col = "blue",  lwd = 2)
lines(x, 1 - pt(x, df = 10), col = "green", lwd = 2)

legend("topright",
       legend = c("Normal(0,1)", "t(df=1)", "t(df=3)", "t(df=10)"),
       col = c("black", "red", "blue", "green"),
       lwd = 2,
       cex = 0.8)


alpha <- 0.03
q <- qnorm(1 - alpha)

abline(h = alpha, col = "blue", lty = 2)
abline(v = q, col = "red",  lty = 2)

text(q, alpha, "0.03 احتمال 0.97", pos = 4)

#           مقایسه عددی کشیدگی

df <- c(5, 7, 10, 30)

excess_kurtosis_t <- 6 / (df - 4)

kurt_table <- data.frame(
  Distribution = c("Normal(0,1)", paste0("t(df=", df, ")")),
  Excess_Kurtosis = c(0, excess_kurtosis_t)
)

print(kurt_table)


#            مقایسه کشیدگی با نمودار میله ای

barplot(kurt_table$Excess_Kurtosis,
        names.arg = kurt_table$Distribution,
        ylab = "Excess Kurtosis",
        main = "مقایسه کشیدگی",
        las = 2)
abline(h = 0, lty = 2)

#         pdf مقایسه کشیدگی با 

x <- seq(-6, 6, length = 2000)

plot(x, dnorm(x),
     type = "l",
     lwd = 2,
     col = "black",
     ylim = c(0, 0.45),
     xlab = "x",
     ylab = "PDF",
     main = "Effect of Kurtosis (Normal vs t) pdf")

lines(x, dt(x, df = 5),  col = "red",   lwd = 2)
lines(x, dt(x, df = 10), col = "blue",  lwd = 2)
lines(x, dt(x, df = 30), col = "green", lwd = 2)

legend("topright",
       legend = c("Normal (Excess=0)",
                  "t(df=5)  (High Kurtosis)",
                  "t(df=10)",
                  "t(df=30) (≈ Normal)"),
       col = c("black", "red", "blue", "green"),
       lwd = 2,
       cex = 0.6)

#    شبیه سازی محاسبه کشیدگی

x_norm <- rnorm(1e5)
x_t5   <- rt(1e5, df = 5)

kurt <- function(x){
  m4 <- mean((x - mean(x))^4)
  s4 <- sd(x)^4
  m4 / s4 - 3   
}

kurt(x_norm)
kurt(x_t5)

#            CDF and PDF مقایسه همزمان

df <- c(3,7,9)
x <- seq(-5, 5, length = 2000)

plot(x, dnorm(x),main = "Pdf and Cdf" ,
     type = "l",
     lwd = 2,
     col = "black",
     xlab = "x",
     ylab = "PDF",
     ylim = c(0, 0.45))

lines(x, dt(x, df), col = "red", lwd = 2)

par(new = TRUE)

plot(x, pnorm(x),
     type = "l",
     lwd = 2,
     col = "black",
     axes = FALSE,
     xlab = "",
     ylab = "",
     ylim = c(0, 1),
     lty = 2)

lines(x, pt(x, df), col = "red", lwd = 2, lty = 2)

axis(side = 4)
mtext("CDF", side = 4, line = 3)

legend("topleft",
       legend = c("Normal PDF", "t(5) PDF",
                  "Normal CDF", "t(5) CDF"),
       col = c("black", "red", "black", "red"),
       lty = c(1, 1, 2, 2),
       lwd = 2,
       cex = 0.8)




