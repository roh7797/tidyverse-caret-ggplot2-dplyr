# =========================================
# COMPLETE R PROJECT CODE
# =========================================

# 9.1 Loading Libraries
install.packages(c("tidyverse","caret","randomForest"))

library(tidyverse)
library(caret)
library(randomForest)


# -----------------------------------------
# 9.2 Data Loading and Inspection
# -----------------------------------------

df <- read_csv("data/sample_data.csv")

glimpse(df)
summary(df)


# -----------------------------------------
# Data Cleaning + Feature Engineering
# -----------------------------------------

df_clean <- df %>%
filter(!is.na(income)) %>%
select(age, income, education, label) %>%
mutate(
income_log = log(income + 1)
)


# -----------------------------------------
# 9.3 Data Manipulation with dplyr
# -----------------------------------------

df_clean %>%
group_by(label) %>%
summarise(
mean_age = mean(age),
n = n()
)


# -----------------------------------------
# 9.4 Visualization with ggplot2
# -----------------------------------------

ggplot(
df_clean,
aes(x = age, fill = label)
)+

geom_histogram(
binwidth = 5,
alpha = 0.7
)+

labs(
title = "Age Distribution by Class",
x = "Age",
y = "Count"
)+

theme_minimal()+

scale_fill_manual(
values = c(
"#4f8ef7",
"#a855f7"
)
)


# -----------------------------------------
# Train / Test Split
# -----------------------------------------

set.seed(42)

train_index <- createDataPartition(
df_clean$label,
p = 0.70,
list = FALSE
)

df_train <- df_clean[train_index, ]
df_test  <- df_clean[-train_index, ]


# -----------------------------------------
# 9.5 Model Training with caret
# -----------------------------------------

ctrl <- trainControl(
method = "cv",
number = 10,
classProbs = TRUE,
summaryFunction = twoClassSummary
)


# Random Forest Model

set.seed(42)

rf_model <- train(
label ~ .,
data = df_train,
method = "rf",
trControl = ctrl,
metric = "ROC"
)


print(rf_model)


# -----------------------------------------
# Predictions
# -----------------------------------------

pred <- predict(
rf_model,
df_test
)

confusionMatrix(
pred,
df_test$label
)
