library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

#QUESTION 1

# (a)
flowers <- datasets::iris
head(flowers)
dim(flowers)
table(flowers$Species)

# Sepal.Length Sepal.Width Petal.Length Petal.Width Species
# 1          5.1         3.5          1.4         0.2  setosa
# 2          4.9         3.0          1.4         0.2  setosa
# 3          4.7         3.2          1.3         0.2  setosa
# 4          4.6         3.1          1.5         0.2  setosa
# 5          5.0         3.6          1.4         0.2  setosa
# 6          5.4         3.9          1.7         0.4  setosa
# > dim(flowers)
# [1] 150   5
# > table(flowers$Species)
# 
# setosa versicolor  virginica 
# 50         50         50 

# (b)
set.seed(1400)
train_rows <- createDataPartition(flowers$Species, p = 0.80, list = FALSE)
train_data <- flowers[train_rows, ]
test_data  <- flowers[-train_rows, ]
data.frame(training_rows = nrow(train_data), test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)

# (c)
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

# CART 
# 
# 120 samples
# 4 predictor
# 3 classes: 'setosa', 'versicolor', 'virginica' 
# 
# No pre-processing
# Resampling: None 
# > rpart.plot(tree_fit$finalModel, extra = 0)

# (d)
tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(observed = test_data$Species, predicted = tree_pred)
head(tree_results)
length(tree_pred)

# > head(tree_results)
# observed predicted
# 1   setosa    setosa
# 2   setosa    setosa
# 3   setosa    setosa
# 4   setosa    setosa
# 5   setosa    setosa
# 6   setosa    setosa
# > length(tree_pred)
# [1] 30

# (e)
tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
tree_cm$table

# > tree_cm$table
# Reference
# Prediction   setosa versicolor virginica
# setosa         10          0         0
# versicolor      0         10         2
# virginica       0          0         8

# (f)
#The first split is on Petal.Length at a cutoff of 2.4 (Petal.Length < 2.4). 
#Flowers meeting that condition (the "yes" branch) end in a terminal node that predicts setosa.

#QUESTION 2

# (a)
set.seed(1402)
forest_25 <- train(Species ~ ., data = train_data, method = "rf",
                   trControl = control, tuneGrid = data.frame(mtry = 2),
                   ntree = 25, importance = TRUE)
set.seed(1402)
forest_100 <- train(Species ~ ., data = train_data, method = "rf",
                    trControl = control, tuneGrid = data.frame(mtry = 2),
                    ntree = 100, importance = TRUE)
set.seed(1402)
forest_500 <- train(Species ~ ., data = train_data, method = "rf",
                    trControl = control, tuneGrid = data.frame(mtry = 2),
                    ntree = 500, importance = TRUE)
forest_500

# Random Forest 
# 
# 120 samples
# 4 predictor
# 3 classes: 'setosa', 'versicolor', 'virginica' 
# 
# No pre-processing
# Resampling: None 

# (b)
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(forest_25$finalModel$err.rate[25, "OOB"],
                forest_100$finalModel$err.rate[100, "OOB"],
                forest_500$finalModel$err.rate[500, "OOB"]))
ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()

#c 
#There seems to be no meaningful change in the error between 25, 100, and 500 trees used

# (d)
oob_curve <- data.frame(trees = 1:500,
                        oob_error = forest_500$finalModel$err.rate[, "OOB"])
ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far", y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()

#yes, the error settling seems to happen around 75-90 trees used, the first hundred trees seem to have quite a bit of volatility in error before settling.

# (e)
forest_importance <- varImp(forest_500)
plot(forest_importance)
#petal length and petal width have the largest displayed scores

# (f)
forest_pred <- predict(forest_500, newdata = test_data)
length(forest_pred)
forest_cm <- confusionMatrix(data = forest_pred, reference = test_data$Species)
forest_cm$table
# output:
# Reference
# Prediction   setosa versicolor virginica
# setosa         10          0         0
# versicolor      0         10         2
# virginica       0          0         8










