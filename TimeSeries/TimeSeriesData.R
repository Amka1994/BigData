


library(zoo)
library(forecast)


#Өгөгдлийг унших, бүтэц, тойм
airfare <- read.csv("airfare.csv")
str(airfare)
summary(airfare)
warner <- read.csv("warner_music.csv")
str(warner)
summary(warner)
amazon <- read.csv("amazon_web_services.csv")
str(amazon)
summary(amazon)


#% 1. Жил бүрийн дундаж тарифыг тооцоолох
plot(airfare$Year, airfare$Airfare,
        type = "o",
        xlab = "Жил",
        ylab = "Дундаж тариф",
        main = "Жил бүрийн дундаж агаарын тээврийн тариф")

#% 2. 3 жил дундажаар 2019 оны тарифыг таамаглах
# 3 жилийн гулсах дундаж
ma3 <- rollmean(airfare$Airfare, k=3, fill=NA)

# 2019 таамаглал = сүүлийн 3 жилийн дундаж
forecast_2019 <- mean(tail(airfare$Airfare, 3))
cat("2019 оны таамаглал:", forecast_2019, "$\n")

# График
plot(airfare$Year, airfare$Airfare,
     type="b",
     main="n = 3 буюу өмнөх гурван жилийн бодит утгын дунджаар таамаглав. ",
     xlab="Жил", ylab="Тариф ($)",
     xlim=c(min(airfare$Year), 2020))

lines(airfare$Year, ma3, col="blue", lwd=2)
points(2019, forecast_2019, col="red", pch=19, cex=2)
text(2019, forecast_2019, 
     labels=paste("2019:", round(forecast_2019,2)), 
     pos=3, col="red")



#% 3. 2018 он хүртэлх таамагласан утгууд дээр алдааны хэмжүүрүүдийг тооцно.

actual <- airfare$Airfare[!is.na(ma3)]
predicted <- ma3[!is.na(ma3)]

MAE <- mean(abs(actual - predicted))
MSE <- mean((actual - predicted)^2)
RMSE <- sqrt(MSE)   
MAPE <- mean(abs((actual - predicted) / actual)) * 100

cat("MAE:", round(MAE, 2), "\n")
cat("MSE:", round(MSE, 2), "\n")        
cat("RMSE:", round(RMSE, 2), "\n")
cat("MAPE:", round(MAPE, 2), "%\n")


#% 4. α = 0.2 үед энгийн экспоненциал тэгшитгэлийн аргаар 2019 оны тарифын таамаглал хэд вэ?


# SES загвар
airfare_ts <- ts(airfare$Airfare, start=min(airfare$Year), frequency=1)
ses_model <- ses(airfare_ts, alpha=0.2, h=1)

# 2019 таамаглал
cat("2019 таамаглал:", round(ses_model$mean[1], 2), "$\n")

# График
plot(ses_model,
     main="SES таамаглал (α=0.2)",
     xlab="Жил",
     ylab="Тариф ($)")
points(2019, ses_model$mean[1], col="red", pch=19, cex=2)
text(2019, ses_model$mean[1],
     labels=paste("2019 он:", round(ses_model$mean[1], 2), "$"),
     pos=3, col="red", cex=0.9)


#% 5. α = 0.2 загварын алдааны хэмжүүрүүдийг тооцно.

ses_forecast <- ses_model$fitted    

actual <- airfare$Airfare

# Алдааны хэмжүүрүүд
MAE_ses  <- mean(abs(actual - ses_forecast))
MSE_ses  <- mean((actual - ses_forecast)^2)
RMSE_ses <- sqrt(MSE_ses)
MAPE_ses <- mean(abs(actual - ses_forecast)/actual) * 100

cat("SES (α=0.2) алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_ses, 2), "\n")
cat("MSE:", round(MSE_ses, 2), "\n")
cat("RMSE:", round(RMSE_ses, 2), "\n")
cat("MAPE:", round(MAPE_ses, 2), "%\n")


#% 6. α = 0.8 ашиглан энгийн экспоненциал тэгшитгэлийн аргаар 2019 оны тарифыг таамаглана.

# SES_08 загвар
airfare_ts <- ts(airfare$Airfare, start=min(airfare$Year), frequency=1)
ses_model_08 <- ses(airfare_ts, alpha=0.8, h=1)

# 2019 таамаглал
cat("2019 таамаглал:", round(ses_model_08$mean[1], 2), "$\n")

# График
plot(ses_model_08,
     main="SES таамаглал (α=0.8)",
     xlab="Жил",
     ylab="Тариф ($)")
points(2019, ses_model_08$mean[1], col="red", pch=19, cex=2)
text(2019, ses_model_08$mean[1],
     labels=paste("2019 он:", round(ses_model_08$mean[1], 2), "$"),
     pos=3, col="red", cex=0.9)


#% 7. α = 0.8 загварын алдааны хэмжүүрүүдийг тооцно.
ses_forecast_08 <- ses_model_08$fitted
actual <- airfare$Airfare
MAE_ses_08  <- mean(abs(actual - ses_forecast_08))
MSE_ses_08  <- mean((actual - ses_forecast_08)^2)
RMSE_ses_08 <- sqrt(MSE_ses_08)
MAPE_ses_08 <- mean(abs(actual - ses_forecast_08)/actual) * 100

cat("SES (α=0.8) алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_ses_08, 2), "\n")
cat("MSE:", round(MSE_ses_08, 2), "\n")
cat("RMSE:", round(RMSE_ses_08, 2), "\n")
cat("MAPE:", round(MAPE_ses_08, 2), "%\n")


#Warner Music Group-ийн улирлын орлогын таамаглал



#% 1. Жил бүрийн дундаж тарифыг тооцоолох
warner$Index <- 1:nrow(warner)

plot(warner$Index, warner$Revenue,
     type = "o",
     xlab = "Улирал",
     ylab = "Орлого (сая $)",
     main = "Улирал бүрийн Warner Music Group-ийн орлого",
     xaxt = "n")
axis(1, at = warner$Index, labels = warner$Quarter, las = 2, cex.axis = 0.7)

#% 2. Шугаман регрессээр тренд загварчлах

# Хугацааны индекс үүсгэх
warner$t <- 1:nrow(warner)

# Шугаман регрессийн загвар
model <- lm(Revenue ~ t, data = warner)
summary(model)

# t коэффициент
cat("Улирал бүр орлого дунджаар", round(coef(model)["t"], 2), "сая $-аар өөрчлөгдөж байна\n")

# График
plot(warner$t, warner$Revenue,
     type = "o",
     xlab = "Улирал",
     ylab = "Орлого (сая $)",
     main = "Шугаман регресс тренд",
     xaxt = "n")
axis(1, at = warner$t, labels = warner$Quarter, las = 2, cex.axis = 0.7)
abline(model, col = "red", lwd = 2)
legend("topleft", legend = c("Бодит орлого", "Тренд шугам"),
       col = c("black", "red"), lty = 1, pch = c(1, NA))

#% 10. Шугаман регрессийн алдааны хэмжүүрүүд

actual_w    <- warner$Revenue
predicted_w <- fitted(model)

MAE_lm  <- mean(abs(actual_w - predicted_w))
MSE_lm  <- mean((actual_w - predicted_w)^2)
RMSE_lm <- sqrt(MSE_lm)
MAPE_lm <- mean(abs((actual_w - predicted_w) / actual_w)) * 100

cat("Шугаман регрессийн алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_lm, 2), "\n")
cat("MSE:", round(MSE_lm, 2), "\n")
cat("RMSE:", round(RMSE_lm, 2), "\n")
cat("MAPE:", round(MAPE_lm, 2), "%\n")

#% 11. Тренд + улирлын нөлөө хамтад нь загварчлах

# Улирлын нэр гаргах (Q1, Q2, Q3, Q4)
warner$Q <- factor(sub(".*Q", "Q", warner$Quarter))

# Жил бүр хамгийн өндөр орлоготой улирлыг reference болгох
avg_by_q <- tapply(warner$Revenue, warner$Q, mean)
cat("Улирал тус бүрийн дундаж орлого:\n")
print(round(avg_by_q, 2))

ref_q <- names(which.max(avg_by_q))
cat("Reference улирал:", ref_q, "\n")

warner$Q <- relevel(warner$Q, ref = ref_q)

# Тренд + улирлын загвар
model2 <- lm(Revenue ~ t + Q, data = warner)
summary(model2)

# Q2 коэффициент тайлбар
coef_q2 <- coef(model2)["QQ2"]
cat("\nQ2 коэффициент:", round(coef_q2, 2),
    "\n=> Q2 улирал нь", ref_q, "-аас дунджаар",
    round(abs(coef_q2), 2), "сая $-аар",
    ifelse(coef_q2 > 0, "өндөр", "доогуур"), "байна\n")

#% 12. Хоёр дахь регрессийн алдааны хэмжүүрүүд ба харьцуулалт

predicted_w2 <- fitted(model2)

MAE_lm2  <- mean(abs(actual_w - predicted_w2))
MSE_lm2  <- mean((actual_w - predicted_w2)^2)
RMSE_lm2 <- sqrt(MSE_lm2)
MAPE_lm2 <- mean(abs((actual_w - predicted_w2) / actual_w)) * 100

cat("Тренд + Улирлын загварын алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_lm2, 2), "\n")
cat("MSE:", round(MSE_lm2, 2), "\n")
cat("RMSE:", round(RMSE_lm2, 2), "\n")
cat("MAPE:", round(MAPE_lm2, 2), "%\n")

# RMSE харьцуулалт
cat("\n--- RMSE харьцуулалт ---\n")
cat("Зөвхөн тренд (model1) RMSE:", round(RMSE_lm, 2), "\n")
cat("Тренд + Улирал (model2) RMSE:", round(RMSE_lm2, 2), "\n")
if (RMSE_lm2 < RMSE_lm) {
  cat("=> Улирлын нөлөөг оруулснаар загвар", round(RMSE_lm - RMSE_lm2, 2), "-аар сайжирсан\n")
} else {
  cat("=> Улирлын нөлөөг оруулснаар загвар сайжраагүй\n")
}

#% 13. 2022 оны Q1-Q4 таамаглал

# 2022 оны t утгууд (датанд 25 мөр байгаа тул 26-29)
new_data <- data.frame(
  t = 26:29,
  Q = factor(c("Q1", "Q2", "Q3", "Q4"), levels = levels(warner$Q))
)

forecast_2022 <- predict(model2, newdata = new_data)

cat("2022 оны улирлын орлогын таамаглал:\n")
for (i in 1:4) {
  cat(paste0("2022Q", i, ": "), round(forecast_2022[i], 2), "сая $\n")
}

cat("\nТусгай тэмдэглэл - 2022 Q4 орлогын таамаглал:",
    round(forecast_2022[4], 2), "сая $\n")


#Amazon-ийн улирлын орлогын таамаглал

amazon$Index <- 1:nrow(amazon)

plot(amazon$Index, amazon$Revenue,
     type = "o",
     xlab = "Улирал",
     ylab = "Орлого (сая $)",
     main = "Улирал бүрийн Amazon-ийн орлого",
     xaxt = "n")
axis(1, at = amazon$Index, labels = amazon$Quarter, las = 2, cex.axis = 0.7)

#% 2. Шугаман регрессээр тренд загварчлах

# Хугацааны индекс
amazon$t <- 1:nrow(amazon)

# Шугаман регрессийн загвар
model_amz <- lm(Revenue ~ t, data = amazon)
summary(model_amz)

# Slope коэффициент тайлбар
slope <- round(coef(model_amz)["t"], 2)
cat("Slope коэффициент:", slope, "\n")
cat("=> Улирал бүр Amazon-ийн орлого дунджаар", slope, "сая $-аар өөрчлөгдөж байна\n")

# График
plot(amazon$t, amazon$Revenue,
     type = "o",
     xlab = "Улирал",
     ylab = "Орлого (сая $)",
     main = "Amazon орлого + Шугаман тренд",
     xaxt = "n")
axis(1, at = amazon$t, labels = amazon$Quarter, las = 2, cex.axis = 0.7)
abline(model_amz, col = "red", lwd = 2)
legend("topleft", legend = c("Бодит орлого", "Тренд шугам"),
       col = c("black", "red"), lty = 1, pch = c(1, NA))

#% 3. Шугаман регрессийн алдааны хэмжүүрүүд

actual_amz    <- amazon$Revenue
predicted_amz <- fitted(model_amz)

MAE_amz  <- mean(abs(actual_amz - predicted_amz))
MSE_amz  <- mean((actual_amz - predicted_amz)^2)
RMSE_amz <- sqrt(MSE_amz)
MAPE_amz <- mean(abs((actual_amz - predicted_amz) / actual_amz)) * 100

cat("Amazon шугаман регрессийн алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_amz, 2), "\n")
cat("MSE:", round(MSE_amz, 2), "\n")
cat("RMSE:", round(RMSE_amz, 2), "\n")
cat("MAPE:", round(MAPE_amz, 2), "%\n")
cat("=> Загварын таамаглал дунджаар", round(MAPE_amz, 2), "%-ийн алдаатай байна\n")

#% 4. Log-linear (экспоненциал) регресс

model_log <- lm(log(Revenue) ~ t, data = amazon)

# Бодит утга руу буцааж хөрвүүлэх
predicted_log <- exp(fitted(model_log))

MAE_log  <- mean(abs(actual_amz - predicted_log))
MSE_log  <- mean((actual_amz - predicted_log)^2)
RMSE_log <- sqrt(MSE_log)
MAPE_log <- mean(abs((actual_amz - predicted_log) / actual_amz)) * 100

cat("Log-linear регрессийн алдааны хэмжүүрүүд:\n")
cat("MAE:", round(MAE_log, 2), "\n")
cat("MSE:", round(MSE_log, 2), "\n")
cat("RMSE:", round(RMSE_log, 2), "\n")
cat("MAPE:", round(MAPE_log, 2), "%\n")

# Харьцуулалт
cat("\n--- MAPE харьцуулалт ---\n")
cat("Шугаман регресс MAPE:", round(MAPE_amz, 2), "%\n")
cat("Log-linear регресс MAPE:", round(MAPE_log, 2), "%\n")
if (MAPE_log < MAPE_amz) {
  cat("=> Log-linear загвар илүү тохиромжтой —",
      "Amazon-ийн орлого экспоненциал өсөлттэй байна\n")
} else {
  cat("=> Шугаман загвар илүү тохиромжтой\n")
}

# График харьцуулалт
plot(amazon$t, amazon$Revenue,
     type = "o", xlab = "Улирал", ylab = "Орлого (сая $)",
     main = "Шугаман vs Log-linear регресс", xaxt = "n")
axis(1, at = amazon$t, labels = amazon$Quarter, las = 2, cex.axis = 0.7)
abline(model_amz, col = "red", lwd = 2, lty = 2)
lines(amazon$t, predicted_log, col = "blue", lwd = 2)
legend("topleft",
       legend = c("Бодит орлого", "Шугаман", "Log-linear"),
       col = c("black", "red", "blue"),
       lty = c(1, 2, 1), pch = c(1, NA, NA))

#% 5. Log-linear загвараар 2022 оны Q1-Q4 таамаглал

# Amazon дата хэдэн мөртэй байгааг шалгаж t үргэлжлүүлэх
n <- nrow(amazon)
new_data_amz <- data.frame(t = (n + 1):(n + 4))

# Log-linear загвараар таамаглах (exp-р буцааж хөрвүүлэх)
forecast_log_2022 <- exp(predict(model_log, newdata = new_data_amz))

quarters_2022 <- c("2022Q1", "2022Q2", "2022Q3", "2022Q4")
cat("2022 оны улирлын орлогын таамаглал (Log-linear):\n")
for (i in 1:4) {
  cat(quarters_2022[i], ":", round(forecast_log_2022[i], 2), "сая $\n")
}

cat("\nТусгай тэмдэглэл - 2022 Q3 орлогын таамаглал:",
    round(forecast_log_2022[3], 2), "сая $\n")
