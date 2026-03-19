data <- read.csv("telecom.csv", stringsAsFactors = FALSE)

str(data)
summary(data)
table(data$Churn)

data$Churn <- factor(data$Churn, levels = c("Yes", "No"))

data[sapply(data, is.character)] <- lapply(data[sapply(data, is.character)], as.factor)

data <- na.omit(data)

str(data)
table(data$Churn)
colSums(is.na(data))

set.seed(123)

n <- nrow(data)
train_size <- round(0.8 * n)

train_index <- sample(1:n, size = train_size)

train_data <- data[train_index, ]
test_data  <- data[-train_index, ]

table(train_data$Churn)
table(test_data$Churn)
prop.table(table(train_data$Churn))
prop.table(table(test_data$Churn))




# Logistic regression
m1 <- glm(Churn ~ ., data = train_data, family = binomial)

summary(m1)

p1 <- predict(m1, newdata = test_data, type = "response")

y1 <- ifelse(p1 > 0.5, "No", "Yes")
y1 <- factor(y1, levels = c("Yes", "No"))

tab1 <- table(Predicted = y1, Actual = test_data$Churn)
tab1

tp <- tab1["Yes", "Yes"]
fp <- tab1["Yes", "No"]
fn <- tab1["No", "Yes"]
tn <- tab1["No", "No"]

acc <- (tp + tn) / sum(tab1)
sen <- tp / (tp + fn)
spe <- tn / (tn + fp)
pre <- tp / (tp + fp)
f1  <- 2 * pre * sen / (pre + sen)

out1 <- data.frame(
  measure = c("Accuracy", "Sensitivity", "Specificity", "Precision", "F1"),
  value = c(acc, sen, spe, pre, f1)
)

tab1
out1

# Linear Discriminant Analysis
library(MASS)

m2 <- lda(Churn ~ ., data = train_data)

p2 <- predict(m2, newdata = test_data)

y2 <- p2$class

tab2 <- table(Predicted = y2, Actual = test_data$Churn)
tab2

tp2 <- tab2["Yes", "Yes"]
fp2 <- tab2["Yes", "No"]
fn2 <- tab2["No", "Yes"]
tn2 <- tab2["No", "No"]

acc2 <- (tp2 + tn2) / sum(tab2)
sen2 <- tp2 / (tp2 + fn2)
spe2 <- tn2 / (tn2 + fp2)
pre2 <- tp2 / (tp2 + fp2)
f12  <- 2 * pre2 * sen2 / (pre2 + sen2)

out2 <- data.frame(
  measure = c("Accuracy", "Sensitivity", "Specificity", "Precision", "F1"),
  value = c(acc2, sen2, spe2, pre2, f12)
)

out2
# Naive Bayes

library(e1071)

m3 <- naiveBayes(Churn ~ ., data = train_data)

p3 <- predict(m3, newdata = test_data)

tab3 <- table(Predicted = p3, Actual = test_data$Churn)
tab3

tp3 <- tab3["Yes", "Yes"]
fp3 <- tab3["Yes", "No"]
fn3 <- tab3["No", "Yes"]
tn3 <- tab3["No", "No"]

acc3 <- (tp3 + tn3) / sum(tab3)
sen3 <- tp3 / (tp3 + fn3)
spe3 <- tn3 / (tn3 + fp3)
pre3 <- tp3 / (tp3 + fp3)
f13  <- 2 * pre3 * sen3 / (pre3 + sen3)

out3 <- data.frame(
  measure = c("Accuracy", "Sensitivity", "Specificity", "Precision", "F1"),
  value = c(acc3, sen3, spe3, pre3, f13)
)

out3


# Summary

cat("\nModel 1: Logistic Regression\n")
print(tab1)
print(out1)

cat("\nModel 2: LDA\n")
print(tab2)
print(out2)

cat("\nModel 3: Naive Bayes\n")
print(tab3)
print(out3)