
## using svmLinear
trctrl = trainControl(method = "cv", number = 10)

## use model Lookup and info
caret::modelLookup("svmLinear")
caret::getModelInfo("svmLinear")

## available tuning parameter: C
tune_grid = expand.grid(C= 1:10)

set.seed(723)
svm.model <- train(Attrition ~.,
                   data = train_df,
                   method = "svmLinear",
                   tuneGrid = tune_grid,
                   trControl = trctrl,
                   preProcess = c("center", "scale"))

svm.model$finalModel

svm_prediction <- predict(svm.model,
                          newdata = select(test_df, -Attrition),
                          type = "raw")
caret::confusionMatrix(data = svm_prediction,
                       reference = test_df$Attrition)

## using svmPoly

trctrl = trainControl(method = "cv", number = 10)

## available tuning parameters: degree, scale, C
tune_grid = expand.grid(degree = c(2, 3),
                        scale = c(0.1),
                        C = c(1, 2, 3))
set.seed(723)
svm.model <- train(Attrition ~.,
                   data = train_df,
                   method = "svmPoly",
                   trControl = trctrl,
                   tunGrid = tune_grid,
                   preProcess = c("center", "scale"))
smv.model

svm_prediction <- predict(svm.model,
                          newdata = select(test_df, -Attrition),
                          type = "raw")
caret::confusionMatrix(data = svm_prediction,
                       reference = test_df$Attrition)

## using svmRadial

trctrl = trainControl(method = "cv", number = 10)

# available tuning parameters: sigma, C
# large sigma creates smoother (more linear) boundary but can underfit
# smaller sigma creates less smooth boundary but can overfit

tune_grid = expand.grid(sigma = c(0.01, 0.05, 0.1),
                        C = c(1, 2, 3))
set.seed(723)
svm.model <- train(Attrition ~.,
                   data = train_df,
                   method = "svmRadial",
                   trControl = trctrl,
                   tuneGrid = tune_grid,
                   preProcess = c("center", "scale"))
svm.model 