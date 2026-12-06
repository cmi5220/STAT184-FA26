
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

# Problem 1

flowers <- datasets::iris

head(flowers)
dim(flowers)
table(flowers$Species)

set.seed(1400)

train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)

train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

data.frame(
  training_rows = nrow(train_data),
  test_rows = nrow(test_data)
)

table(train_data$Species)
table(test_data$Species)

control <- trainControl(method = "none")

set.seed(1401)

tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)

tree_fit

rpart.plot(tree_fit$finalModel, extra = 0)

tree_pred <- predict(tree_fit, newdata = test_data)

tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)

head(tree_results)
length(tree_pred)

tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)

tree_cm$table

# Problem 1f
# The first split is Petal.Length < 2.4. If Petal.Length is less than 2.4, the tree predicts setosa.
# Or else, it checks Petal.Width < 1.8. If Petal.Width is less than 1.8, it predicts versicolor. Or else, it predicts virginica.


# Problem 2

set.seed(1402)

forest_25 <- train(
  Species ~ ., data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 25,
  importance = TRUE
)

set.seed(1402)

forest_100 <- train(
  Species ~ ., data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 100,
  importance = TRUE
)

set.seed(1402)

forest_500 <- train(
  Species ~ ., data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 500,
  importance = TRUE
)

forest_500

forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)

ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    x = "Number of trees",
    y = "OOB error proportion",
    title = "Three random forests: same data and mtry"
  ) +
  theme_bw()

# Problem 2c  
# The OOB error stays the same at 0.05 as the number of trees increases from 25 to 100 to 500.
# Increasing the number of trees does not improve the OOB error.

oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    x = "Number of trees used so far",
    y = "OOB error proportion",
    title = "OOB error as the 500-tree forest grows"
  ) +
  theme_bw()

# Problem 2d
# The OOB error initially increases slightly above 0.06, then fluctuates as more trees are added. Eventually, the error settles around 0.05.

forest_importance <- varImp(forest_500)

plot(forest_importance)

forest_pred <- predict(forest_500, newdata = test_data)

length(forest_pred)

forest_cm <- confusionMatrix(
  data = forest_pred,
  reference = test_data$Species
)
forest_cm$table
# Problem 2e
# Petal width and petal length are the most important variables for predicting flower species.
# For virginica, petal width is above 100 and petal length is around 70-80.
# For setosa, petal length is slightly above 60 and petal width is around 60.
# For versicolor, petal width is slightly above 80 and petal length is around 80. Sepal length and sepal width have much lower importance.

 
