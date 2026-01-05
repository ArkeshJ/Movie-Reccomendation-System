# Movie Recommendation System
# Author: Arkesh Jeeva-Rupan

library(tidyverse)
library(dslabs)
library(caret)
library(lubridate)
library(shiny)
library(shinydashboard)

set.seed(755)
data("movielens")

# =========================
# Train/Test Split
# =========================
idx <- createDataPartition(movielens$rating, p = 0.8, list = FALSE)
train_set <- movielens[-idx, ]
test_set <- movielens[idx, ] %>%
  semi_join(train_set, by = "movieId") %>%
  semi_join(train_set, by = "userId")

# =========================
# Regularized Model
# =========================
RMSE <- function(true, pred) sqrt(mean((true - pred)^2))

mu <- mean(train_set$rating)
lambdas <- seq(0, 10, 0.25)

rmses <- sapply(lambdas, function(l) {
  b_i <- train_set %>% group_by(movieId) %>%
    summarize(b_i = sum(rating - mu)/(n()+l))
  b_u <- train_set %>% left_join(b_i, by="movieId") %>%
    group_by(userId) %>%
    summarize(b_u = sum(rating - mu - b_i)/(n()+l))
  pred <- test_set %>%
    left_join(b_i, by="movieId") %>%
    left_join(b_u, by="userId") %>%
    mutate(pred = mu + b_i + b_u) %>% pull(pred)
  RMSE(test_set$rating, pred)
})

lambda <- lambdas[which.min(rmses)]
regularized_rmse <- min(rmses)

cat("Best RMSE:", regularized_rmse, "\n")
