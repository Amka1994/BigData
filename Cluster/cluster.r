setwd("d:/hicheel/ihugugdul/Cluster")
emp <- read.csv("Employees.csv")
str(emp)

# Мөр, баганы тоо шалгах
cat("Мөрийн тоо:", nrow(emp), "\n")
cat("Баганын тоо:", ncol(emp), "\n")

key_vars <- c("Age", "MonthlyIncome", "PercentSalaryHike", "YearsAtCompany")
print(summary(emp[, key_vars]))

print(colSums(is.na(emp)))
cat("Нийт дутуу утга:", sum(is.na(emp)), "\n")

# Тоон хувьсагчдыг сонгож шинэ дата фрейм үүсгэх
key_vars <- c("Age", "MonthlyIncome", "PercentSalaryHike", "YearsAtCompany")
emp_num <- emp[, key_vars]

cat("Стандартчилахын өмнө:\n")
print(summary(emp_num))

# scale() ашиглан стандартчилах (дундаж=0, sd=1)
emp_scaled <- as.data.frame(scale(emp_num))

cat("\nСтандартчилсан дараа:\n")
print(summary(emp_scaled))

# Elbow plot — оновчтой k тоог тодорхойлох
set.seed(42)
wss <- sapply(1:10, function(k) {
  kmeans(emp_scaled, centers = k, nstart = 25)$tot.withinss
})

plot(1:10, wss, type = "b", pch = 19, col = "steelblue",
     xlab = "Cluster-ийн тоо (k)",
     ylab = "Нийт дотоод квадрат нийлбэр (WSS)",
     main = "Elbow Plot — Оновчтой k тодорхойлох")
abline(v = which(diff(diff(wss)) == max(diff(diff(wss)))) + 1,
       col = "red", lty = 2)

# K-means clustering k=4
set.seed(42)
km_model <- kmeans(emp_scaled, centers = 4, nstart = 50)

# Кластер бүрт хэдэн ажилтан багтсаныг гаргах
cat("Кластер бүрийн ажилтны тоо:\n")
print(table(km_model$cluster))

# tot.withinss
cat("\nНийт дотоод квадрат нийлбэр (tot.withinss):", km_model$tot.withinss, "\n")
cat("Кластер хоорондын квадрат нийлбэр (betweenss):", km_model$betweenss, "\n")

# Silhouette width
library(cluster)
sil <- silhouette(km_model$cluster, dist(emp_scaled))
cat("\nДундаж silhouette width:", mean(sil[, 3]), "\n")
plot(sil, border = NA, main = "Silhouette Plot (k=4)")

# Кластерийн чанарын үнэлгээ (cluster багцаар — fpc шаардлагагүй)
d <- dist(emp_scaled, method = "euclidean")

# Average silhouette width
avg_sil <- mean(sil[, 3])

# Dunn index гараар тооцох
intra <- km_model$withinss / table(km_model$cluster)
inter <- as.matrix(d)
dunn_idx <- min(tapply(inter, list(km_model$cluster[row(inter)],
                                   km_model$cluster[col(inter)]), mean)[
                  outer(1:4, 1:4, "!=")]) / max(intra)

cat("\n--- Кластерийн чанарын үнэлгээ ---\n")
cat("Average silhouette width:", round(avg_sil, 4), "\n")
cat("Dunn index:              ", round(dunn_idx, 4), "\n")

cat("\nSilhouette дүгнэлт: ")
if (avg_sil > 0.7) {
  cat("Маш сайн кластер\n")
} else if (avg_sil > 0.5) {
  cat("Сайн кластер\n")
} else if (avg_sil > 0.25) {
  cat("Дунд зэрэг кластер\n")
} else {
  cat("Сул кластер — k тоог өөрчлөх хэрэгтэй\n")
}

cat("Dunn index дүгнэлт: ")
if (dunn_idx > 1) {
  cat("Кластерууд сайн тусдаа\n")
} else if (dunn_idx > 0.5) {
  cat("Дунд зэрэг тусдаа\n")
} else {
  cat("Кластерууд давхацсан байж болзошгүй\n")
}

# Кластер бүрийн онцлог тайлбарлах
emp_num$Cluster <- km_model$cluster

cluster_summary <- aggregate(. ~ Cluster, data = emp_num, FUN = mean)
cluster_summary[, -1] <- round(cluster_summary[, -1], 2)
cluster_summary <- cluster_summary[order(cluster_summary$Cluster), ]

cat("\nКластер бүрийн дундаж утгууд:\n")
print(cluster_summary)

# Кластер бүрт нэр өгөх
cluster_summary$Нэр <- NA
for (i in 1:nrow(cluster_summary)) {
  age    <- cluster_summary$Age[i]
  income <- cluster_summary$MonthlyIncome[i]
  hike   <- cluster_summary$PercentSalaryHike[i]
  years  <- cluster_summary$YearsAtCompany[i]

  if (income == max(cluster_summary$MonthlyIncome)) {
    cluster_summary$Нэр[i] <- "Ахлах туршлагатай ажилтан"
  } else if (years == max(cluster_summary$YearsAtCompany) && income < median(cluster_summary$MonthlyIncome)) {
    cluster_summary$Нэр[i] <- "Удаан ажилласан дунд орлоготой ажилтан"
  } else if (age == min(cluster_summary$Age)) {
    cluster_summary$Нэр[i] <- "Залуу шинэ ажилтан"
  } else {
    cluster_summary$Нэр[i] <- "Дунд шатны ажилтан"
  }
}

cat("\nКластер бүрийн нэр:\n")
print(cluster_summary[, c("Cluster", "Нэр")])

# Distance matrix үүсгэх
key_vars <- c("Age", "MonthlyIncome", "PercentSalaryHike", "YearsAtCompany")
emp_num2 <- emp[, key_vars]
emp_scaled2 <- scale(emp_num2)

dist_matrix <- dist(emp_scaled2, method = "euclidean")

cat("\nDistance matrix хэмжээ:", attr(dist_matrix, "Size"), "x", attr(dist_matrix, "Size"), "\n")
cat("Хамгийн бага зай:", round(min(dist_matrix), 4), "\n")
cat("Хамгийн их зай: ", round(max(dist_matrix), 4), "\n")
cat("Дундаж зай:     ", round(mean(dist_matrix), 4), "\n")

# Hierarchical clustering — Ward.D2 арга
hc_model <- hclust(dist_matrix, method = "ward.D2")

# Dendrogram
plot(hc_model,
     main  = "Dendrogram — Ward Linkage",
     xlab  = "Ажилтнууд",
     ylab  = "Зай (Height)",
     labels = FALSE,
     hang  = -1)

# k=4 кластерын хилийг тэмдэглэх
rect.hclust(hc_model, k = 4, border = c("red", "blue", "green", "purple"))

# Dendrogram-оос 4 кластер таслах
hc_clusters <- cutree(hc_model, k = 4)

cat("\nКластер бүрийн ажилтны тоо:\n")
print(table(hc_clusters))

# ClusterID-г анхны өгөгдөлтэй нэгтгэх
emp_hc <- emp
emp_hc$ClusterID <- hc_clusters

cat("\nАнхны өгөгдөлтэй нэгтгэсэн (эхний 6 мөр):\n")
print(head(emp_hc[, c(key_vars, "ClusterID")]))

# Кластер бүрийн дундаж утгууд
cat("\nКластер бүрийн дундаж утгууд:\n")
hc_summary <- aggregate(cbind(Age, MonthlyIncome, PercentSalaryHike, YearsAtCompany) ~ ClusterID,
                         data = emp_hc, FUN = mean)
hc_summary[, -1] <- round(hc_summary[, -1], 2)
print(hc_summary)

# Ерөнхий тархалт vs кластер тус бүрийн тархалт
cat("\nЕрөнхий тархалт:\n")
print(summary(emp_hc[, key_vars]))

cat("\nКластер тус бүрийн тархалт:\n")
for (k in sort(unique(emp_hc$ClusterID))) {
  cat("\n--- Кластер", k, "---\n")
  print(summary(emp_hc[emp_hc$ClusterID == k, key_vars]))
}

# Давтамжийн хүснэгт
freq <- as.data.frame(table(ClusterID = emp_hc$ClusterID))
freq$Хувь <- paste0(round(freq$Freq / nrow(emp_hc) * 100, 1), "%")
freq <- rbind(freq, data.frame(ClusterID = "Нийт", Freq = nrow(emp_hc), Хувь = "100%"))

cat("\nКластер бүрийн ажилтны давтамж:\n")
print(freq)
