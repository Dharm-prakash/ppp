# (i) Load and examine dataset
data(USArrests)
str(USArrests)
dim(USArrests)
head(USArrests)
tail(USArrests)
summary(USArrests)

# (ii) Check missing values
colSums(is.na(USArrests))

# (iii) Standardization
x <- scale(USArrests)

# Euclidean distance matrix
d <- dist(x, method = "euclidean")
d

# (iv) Hierarchical clustering
hc1 <- hclust(d, method = "single")
hc2 <- hclust(d, method = "complete")
hc3 <- hclust(d, method = "average")

# Dendrograms
par(mfrow = c(1, 3))

plot(hc1, main = "Single Linkage",
     xlab = "", sub = "", cex = 0.6)

plot(hc2, main = "Complete Linkage",
     xlab = "", sub = "", cex = 0.6)

plot(hc3, main = "Average Linkage",
     xlab = "", sub = "", cex = 0.6)

par(mfrow = c(1, 1))

# Compare linkage methods
cor(d, cophenetic(hc1))
cor(d, cophenetic(hc2))
cor(d, cophenetic(hc3))

# (v) Select complete linkage and form 3 clusters
plot(hc2, main = "Hierarchical Clustering",
     xlab = "", sub = "")

rect.hclust(hc2, k = 3, border = 2:4)

cluster <- cutree(hc2, k = 3)

# (vi) States belonging to each cluster
cluster
table(cluster)
split(rownames(USArrests), cluster)

# (vii) Cluster-wise means
aggregate(USArrests,
          by = list(Cluster = cluster),
          FUN = mean)

# (viii) Cluster profiles
profile <- aggregate(x,
                     by = list(Cluster = cluster),
                     FUN = mean)

profile

barplot(t(as.matrix(profile[, -1])),
        beside = TRUE, col = 2:5,
        names.arg = profile$Cluster,
        legend.text = colnames(x),
        xlab = "Cluster",
        ylab = "Standardized Mean",
        main = "Cluster Profiles")