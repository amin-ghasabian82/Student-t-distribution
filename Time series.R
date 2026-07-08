# بارگذاری کتابخانه‌های مورد نیاز
library(tseries)
library(forecast)

data <- read.table(file.choose(),header = TRUE)

# انتخاب دو سری اول
ts1 <- ts(data$X1)
ts2 <- ts(data$X2)

# ---------------------------------------------------------
# ۱- رسم نمودار سری‌های زمانی اولیه
par(mfrow=c(2,1))
plot(ts1, main="نمودار سری زمانی X1", col="blue", lwd=2)
plot(ts2, main="نمودار سری زمانی X2", col="red", lwd=2)

# ---------------------------------------------------------
# ۲- ایستا کردن داده‌ها (Stationarity)

diff_ts1 <- diff(log(ts1))
diff_ts2 <- diff(log(ts2))

# رسم نمودار داده‌های ایستا شده
par(mfrow=c(2,1))
plot(diff_ts1, main="نمودار X1 پس از لگاریتم و تفاضل (ایستا)", col="blue")
plot(diff_ts2, main="نمودار X2 پس از لگاریتم و تفاضل (ایستا)", col="red")

# تست دیکی-فولر برای تایید ایستایی
adf.test(diff_ts1)
adf.test(diff_ts2)

# ---------------------------------------------------------
# ۳- براورد مدل (Estimation)
model1 <- auto.arima(ts1, stepwise = FALSE, approximation = FALSE)
model2 <- auto.arima(ts2, stepwise = FALSE, approximation = FALSE)

summary(model1)
summary(model2)

# ---------------------------------------------------------
# ۴- پیش‌بینی (Forecasting)

fc1 <- forecast(model1, h = 5)
fc2 <- forecast(model2, h = 5)

par(mfrow=c(2,1))
plot(fc1, main="پیش‌بینی ۵ دوره آینده برای X1", col="blue")
plot(fc2, main="پیش‌بینی ۵ دوره آینده برای X2", col="red")

print(fc1)
print(fc2)


library(ggplot2)
library(forecast)
library(gridExtra)


# X1
ts1 <- ts(data$X1)


# گرفتن لگاریتم برای تثبیت واریانس و برازش مدل
log_ts1 <- log(ts1)
fit1 <- auto.arima(log_ts1)
fc1 <- forecast(fit1, h=5)

# نمودار اول: روند اصلی داده‌ها
plot_main <- autoplot(ts1) +
  ggtitle("روند اصلی سری زمانی (X1)") +
  ylab("مقدار X1") + xlab("زمان") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار دوم: تابع خودهمبستگی (ACF) روی داده‌های لگاریتمی
plot_acf <- ggAcf(log_ts1) +
  ggtitle("تابع خودهمبستگی - ACF (لگاریتم X1)") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار سوم: تابع خودهمبستگی جزئی (PACF) روی داده‌های لگاریتمی
plot_pacf <- ggPacf(log_ts1) +
  ggtitle("تابع خودهمبستگی جزئی - PACF (لگاریتم X1)") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار چهارم: نمودار پیش‌بینی مدل ARIMA
plot_forecast <- autoplot(fc1) +
  ggtitle("پیش‌بینی ۵ دوره آینده (مقیاس لگاریتمی)") +
  ylab("لگاریتم X1") + xlab("زمان") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

grid.arrange(plot_main, plot_forecast, plot_acf, plot_pacf, ncol=2, nrow=2)





# X2
ts2 <- ts(data$X2)

# گرفتن لگاریتم برای تثبیت واریانس و برازش مدل
log_ts2 <- log(ts2)
fit2 <- auto.arima(log_ts2)
fc2 <- forecast(fit2, h=5)


# نمودار اول: روند اصلی داده‌ها
plot_main_x2 <- autoplot(ts2) +
  ggtitle("روند اصلی سری زمانی (X2)") +
  ylab("مقدار X2") + xlab("زمان") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار دوم: تابع خودهمبستگی (ACF) روی داده‌های لگاریتمی
plot_acf_x2 <- ggAcf(log_ts2) +
  ggtitle("تابع خودهمبستگی - ACF (لگاریتم X2)") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار سوم: تابع خودهمبستگی جزئی (PACF) روی داده‌های لگاریتمی
plot_pacf_x2 <- ggPacf(log_ts2) +
  ggtitle("تابع خودهمبستگی جزئی - PACF (لگاریتم X2)") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

# نمودار چهارم: نمودار پیش‌بینی مدل ARIMA
plot_forecast_x2 <- autoplot(fc2) +
  ggtitle("پیش‌بینی ۵ دوره آینده (مقیاس لگاریتمی X2)") +
  ylab("لگاریتم X2") + xlab("زمان") +
  theme_minimal() +
  theme(plot.title = element_text(face="bold", hjust=0.5))

grid.arrange(plot_main_x2, plot_forecast_x2, plot_acf_x2, plot_pacf_x2, ncol=2, nrow=2)

