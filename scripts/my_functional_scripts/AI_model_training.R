
##########################################################################################################
## A functional script that trains AI models
##


## train models using ROC as the performance metric
## 优化版：
## 1) 支持采样策略：none / up / down / smote
## 2) 支持 ROC 作为调参指标
## 3) 增加类别检查，减少因单类fold导致的报错
## 4) 更稳地提取 bestTune 对应性能
## 5) 对测试集评估增加正类显式指定
## 6) 增加详细注释，便于后续维护
## created on 18.04.2026

train.binary.model.func.NEW <- function(
    features,
    training.data,
    testing.data,
    classifier.name,
    seed.n,
    game.name,
    positive.class.name = "With.Falls",
    evalute.metric = "ROC",
    number.folds = 2,
    number.repeats = 5,
    tune.length = 5,
    sampling.method = NULL   # 可选: NULL, "up", "down", "smote"
){
  
  ## ------------------------------------------------------------
  ## 0. 基本准备
  ## ------------------------------------------------------------
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  
  print("Selected features:")
  print(features)
  
  ## ------------------------------------------------------------
  ## 1. 处理训练集标签
  ##    - 确保 class 是 factor
  ##    - 确保 positive.class.name 存在
  ##    - 将 positive class 放在第一个 level，便于 ROC / confusionMatrix 一致解释
  ## ------------------------------------------------------------
  training.dataset$class <- factor(training.dataset$class)
  
  if (!(positive.class.name %in% levels(training.dataset$class))) {
    stop(paste("positive.class.name not found in training data:", positive.class.name))
  }
  
  training.dataset$class <- factor(
    training.dataset$class,
    levels = c(
      positive.class.name,
      setdiff(levels(training.dataset$class), positive.class.name)
    )
  )
  
  ## ------------------------------------------------------------
  ## 2. 检查训练集类别是否有效
  ##    - 必须至少有两个类别
  ##    - 少数类数量至少不小于 folds 数
  ##      否则 repeated CV 中某些fold可能只剩一个类别，导致ROC/Kappa/Accuracy变成NA
  ## ------------------------------------------------------------
  class.counts <- table(training.dataset$class)
  
  if (length(class.counts) < 2) {
    stop("Training data must contain exactly two classes.")
  }
  
  if (any(is.na(training.dataset$class))) {
    stop("Training data contains NA in class column.")
  }
  
  if (min(class.counts) < number.folds) {
    stop(
      paste0(
        "Minority class count (", min(class.counts),
        ") is smaller than number.folds (", number.folds, "). ",
        "Please reduce number.folds or re-check data split."
      )
    )
  }
  
  ## ------------------------------------------------------------
  ## 3. 配置 trainControl
  ##    - 若 evalute.metric == "ROC"，则必须使用 twoClassSummary
  ##    - sampling.method 可选:
  ##         NULL     = 不采样
  ##         "up"     = 上采样
  ##         "down"   = 下采样
  ##         "smote"  = SMOTE
  ##
  ## 注意：
  ## 采样只发生在训练集的重采样内部，不会污染独立测试集
  ## ------------------------------------------------------------
  if (evalute.metric == "ROC") {
    classifier.fitControl <- caret::trainControl(
      method = "repeatedcv",
      number = number.folds,
      repeats = number.repeats,
      savePredictions = "final",
      classProbs = TRUE,
      summaryFunction = caret::twoClassSummary,
      sampling = sampling.method
    )
  } else {
    classifier.fitControl <- caret::trainControl(
      method = "repeatedcv",
      number = number.folds,
      repeats = number.repeats,
      savePredictions = "final",
      classProbs = TRUE,
      sampling = sampling.method
    )
  }
  
  ## ------------------------------------------------------------
  ## 4. 训练模型
  ## ------------------------------------------------------------
  set.seed(seed.n)
  
  model.func <- tryCatch({
    caret::train(
      class ~ .,
      data = training.dataset,
      method = classifier.name,
      trControl = classifier.fitControl,
      tuneLength = tune.length,
      preProcess = c("center", "scale"),
      metric = evalute.metric
    )
  }, error = function(e) {
    message(paste("Training failed:", classifier.name, "|", e$message))
    NULL
  })
  
  if (is.null(model.func)) {
    return(NULL)
  }
  
  ## ------------------------------------------------------------
  ## 5. 从 results 中稳健提取 bestTune 对应行
  ##    不再使用 mean(resample$ROC) == results$ROC 的方式反查，
  ##    因为浮点数比较不稳定
  ## ------------------------------------------------------------
  model.perf <- model.func$results
  best.tune.perf <- model.perf
  
  for (nm in names(model.func$bestTune)) {
    best.tune.perf <- best.tune.perf[
      best.tune.perf[[nm]] == model.func$bestTune[[nm]][1],
      ,
      drop = FALSE
    ]
  }
  
  if (nrow(best.tune.perf) > 1) {
    best.tune.perf <- best.tune.perf[1, , drop = FALSE]
  }
  
  ## ------------------------------------------------------------
  ## 6. 整理 bestTune 参数字符串
  ## ------------------------------------------------------------
  model.paras <- ""
  for (col.n in 1:ncol(model.func$bestTune)) {
    col.name <- names(model.func$bestTune)[col.n]
    col.value <- as.character(model.func$bestTune[1, col.n])
    
    if (model.paras == "") {
      model.paras <- paste(col.name, ": ", col.value, sep = "")
    } else {
      model.paras <- paste(model.paras, ", ", col.name, ": ", col.value, sep = "")
    }
  }
  
  ## ------------------------------------------------------------
  ## 7. 记录训练结果
  ## ------------------------------------------------------------
  model.result <- data.frame(Seed = seed.n)
  model.result$Game <- game.name
  model.result$Classifier <- classifier.name
  model.result$N.Predictors <- ncol(training.data) - 1
  model.result$N.Final.Features <- length(features)
  model.result$Sampling <- ifelse(is.null(sampling.method), "none", sampling.method)
  
  ## 把 bestTune 对应的性能结果拼接进去
  if (ncol(best.tune.perf) > ncol(model.func$bestTune)) {
    model.result <- cbind(
      model.result,
      best.tune.perf[, (ncol(model.func$bestTune) + 1):ncol(best.tune.perf), drop = FALSE]
    )
  }
  
  ## 记录 resample 中的范围信息
  if ("ROC" %in% names(model.func$resample)) {
    model.result$ROCMean <- mean(model.func$resample$ROC, na.rm = TRUE)
    model.result$ROCMax  <- max(model.func$resample$ROC, na.rm = TRUE)
    model.result$ROCMin  <- min(model.func$resample$ROC, na.rm = TRUE)
  } else {
    model.result$ROCMean <- NA_real_
    model.result$ROCMax  <- NA_real_
    model.result$ROCMin  <- NA_real_
  }
  
  if ("Sens" %in% names(model.func$resample)) {
    model.result$Train.Sens.Mean <- mean(model.func$resample$Sens, na.rm = TRUE)
  } else {
    model.result$Train.Sens.Mean <- NA_real_
  }
  
  if ("Spec" %in% names(model.func$resample)) {
    model.result$Train.Spec.Mean <- mean(model.func$resample$Spec, na.rm = TRUE)
  } else {
    model.result$Train.Spec.Mean <- NA_real_
  }
  
  model.result$Final.Tune <- model.paras
  model.result$Features <- paste(features, collapse = ",")
  
  ## ------------------------------------------------------------
  ## 8. 若提供独立测试集，则进行外部验证
  ## ------------------------------------------------------------
  if (!missing(testing.data)) {
    
    testing.dataset.func <- subset(testing.data, select = train.features)
    
    ## 统一测试集因子水平顺序，与训练集保持一致
    testing.dataset.func$class <- factor(
      testing.dataset.func$class,
      levels = levels(training.dataset$class)
    )
    
    ## ----------------------------------------------------------
    ## 8.1 分类预测 + 混淆矩阵
    ## ----------------------------------------------------------
    # pred.func <- predict(model.func, testing.dataset.func)
    pred.func <- tryCatch({
      predict(model.func, newdata = testing.dataset.func)
    }, error = function(e) {
      message(paste("Class prediction failed:", classifier.name, "|", e$message))
      NULL
    })
    
    if (is.null(pred.func)) {
      return(NULL)
    }
    
    first.cm <- caret::confusionMatrix(
      data = pred.func,
      reference = testing.dataset.func$class,
      positive = positive.class.name
    )
    
    model.result$Predict.Accuracy <- round(first.cm$overall["Accuracy"], 3)
    model.result$Predict.Kappa    <- round(first.cm$overall["Kappa"], 3)
    
    by.class <- as.data.frame(t(first.cm$byClass))
    
    ## confusionMatrix$table 的行列顺序依赖levels
    ## 这里沿用你原来的TP/TN/FP/FN记录方式
    model.result$TP <- round(first.cm$table[1, 1], 3)
    model.result$TN <- round(first.cm$table[2, 2], 3)
    model.result$FP <- round(first.cm$table[1, 2], 3)
    model.result$FN <- round(first.cm$table[2, 1], 3)
    
    model.result$Predict.Sensi <- round(by.class$Sensitivity[1], 3)
    model.result$Predict.Speci <- round(by.class$Specificity[1], 3)
    model.result$Predict.Preci <- round(by.class$Precision[1], 3)
    model.result$Pred.Bal.Accu <- round(by.class$`Balanced Accuracy`[1], 3)
    
    ## ----------------------------------------------------------
    ## 8.2 基于测试集概率输出计算 ROC AUC
    ##     - 测试集必须同时包含两个类别，否则 ROC 无法计算
    ## ----------------------------------------------------------
    test.class.counts <- table(testing.dataset.func$class)
    
    if (length(test.class.counts) == 2) {
      #pred.prob <- predict(model.func, newdata = testing.dataset.func, type = "prob")
      pred.prob <- tryCatch({
        predict(model.func, newdata = testing.dataset.func, type = "prob")
      }, error = function(e) {
        message(paste("Probability prediction failed:", classifier.name, "|", e$message))
        NULL
      })
      
      if (is.null(pred.prob)) {
        return(NULL)
      }
      
      test.roc.obj <- tryCatch({
        pROC::roc(
          response = testing.dataset.func$class,
          predictor = pred.prob[[positive.class.name]],
          levels = rev(levels(testing.dataset.func$class)),
          direction = "<"
        )
      }, error = function(e) {
        NULL
      })
      
      model.result$Pred.ROC.AUC <- if (!is.null(test.roc.obj)) {
        as.numeric(pROC::auc(test.roc.obj))
      } else {
        NA_real_
      }
    } else {
      model.result$Pred.ROC.AUC <- NA_real_
    }
    
    ## ----------------------------------------------------------
    ## 8.3 输出测试集概率
    ##     某些模型（例如 svmLinear3 / PenalizedLDA）可能不稳定或无概率输出
    ## ----------------------------------------------------------
    if (classifier.name %in% c("svmLinear3", "PenalizedLDA")) {
      return(list(model.func, first.cm, model.result))
    } else {
      
      pred.prob <- tryCatch({
        predict(model.func, newdata = testing.dataset.func, type = "prob")
      }, error = function(e) {
        message(paste("Probability prediction failed:", classifier.name, "|", e$message))
        NULL
      })
      
      if (is.null(pred.prob)) {
        return(NULL)
      }
      
      pred.prob.df <- cbind(
        testing.dataset.func,
        pred.func,
        pred.prob
      )
      return(list(model.func, first.cm, model.result, pred.prob.df))
    }
    
  } else {
    return(list(model.func, model.result))
  }
}


## train model function with game features
train.binary.model.func <- function(features, training.data, testing.data, classifier.name, seed.n, game.name, positive.class.name, evalute.metric, number.folds, number.repeats, tune.length){
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  print(features)
  
  if (missing(evalute.metric)){
    evalute.metric <- "Accuracy"
  }
  
  if (missing(number.folds)){
    number.folds <- 5
  }
  
  if (missing(number.repeats)){
    number.repeats <- 3
  }
  
  
  if (missing(tune.length)){
    tune.length <- 5
  }
  
  # set up the tune
  classifier.fitControl <- trainControl(method = "repeatedcv",
                                        number = number.folds,
                                        repeats = number.repeats,
                                        savePredictions = T, # for ROC curve
                                        classProbs = TRUE## Estimate class probabilities
  )
  # build the model
  set.seed(seed.n)
  model.func <- caret::train(class ~ ., 
                             data = training.dataset, 
                             method = classifier.name,
                             trControl = classifier.fitControl, 
                             tuneLength = tune.length,
                             preProcess = c("center", "scale"),
                             ## Specify which metric to optimize
                             metric = evalute.metric)
  
  model.resamples <- model.func$resample
  training.accuracy <- mean(model.resamples$Accuracy)
  training.kappa <- mean(model.resamples$Kappa)
  model.perf<- model.func$results
  # print(model.perf)
  # print(training.accuracy)
  # print(training.kappa)
  # best.tune.perf <- model.perf[model.perf$Accuracy==training.accuracy&model.perf$Kappa==training.kappa, ]
  
  model.paras <- ""
  for (col.n in 1:ncol(model.func$bestTune)) {
    col.name <- names(model.func$bestTune)[col.n]
    col.value <- as.character(model.func$bestTune[1, col.n])  
    if (model.paras == ""){
      model.paras <- paste(col.name, ": ", col.value, sep = "")
    } else {
      model.paras <- paste(model.paras, ", ", col.name, ": ", col.value, sep = "")
    }
  }
  
  model.result <- data.frame(Seed=seed.n)
  model.result$Game <- game.name
  model.result$Classifier <- classifier.name
  model.result$N.Predictors <- ncol(training.data)-1
  model.result$N.Final.Features <- length(features)
  model.result$Classifier <- classifier.name
  # print(model.result)
  # print(best.tune.perf)
  # model.result <- cbind(model.result, best.tune.perf[, (ncol(model.func$bestTune)+1):ncol(best.tune.perf)])
  model.result$Accuracy = training.accuracy
  model.result$Kappa = training.kappa
  model.result$AccMax <- max(model.resamples$Accuracy)
  model.result$AccMin <- min(model.resamples$Accuracy)
  model.result$KappaMax <- max(model.resamples$Kappa)
  model.result$KappaMin <- min(model.resamples$Kappa)
  model.result$Final.Tune <- model.paras
  features.str <- as.character(paste(features, collapse = ","))
  model.result$Features <- features.str
  
  
  if (!missing(testing.data)){
    # test the model with a new datasets
    testing.dataset.func <- subset(testing.data, select = train.features)
    pred.func <- predict(model.func, testing.dataset.func)
    first.cm <- confusionMatrix(data = pred.func, testing.dataset.func$class)
    model.result$Predict.Accuracy <- round(first.cm$overall["Accuracy"], 3)
    model.result$Predict.Kappa <- round(first.cm$overall["Kappa"], 3)
    by.class <- as.data.frame(t(first.cm$byClass))
    model.result$TP <- round(first.cm$table[1, 1], 3)
    model.result$TN <- round(first.cm$table[2, 2], 3)
    model.result$FP <- round(first.cm$table[1, 2], 3)
    model.result$FN <- round(first.cm$table[2, 1], 3)
    model.result$Predict.Sensi <- round(by.class$Sensitivity[1], 3)
    model.result$Predict.Speci <- round(by.class$Specificity[1], 3)
    model.result$Predict.Preci <- round(by.class$Precision[1], 3)
    model.result$Pred.Bal.Accu <- round(by.class$`Balanced Accuracy`[1], 3)
    
    ####--- draw ROC cure from testing data ----
    pred <- predict(model.func, newdata = testing.dataset.func, type = "prob")
    positive.class <- levels(testing.dataset.func$class)[1]
    
    test.roc.obj <- tryCatch({
      pROC::roc(
        response = testing.dataset.func$class,
        predictor = pred[[positive.class]],
        levels = rev(levels(testing.dataset.func$class)),
        direction = "<"
      )
    }, error = function(e) {
      NULL
    })
    
    model.result$Pred.ROC.AUC <- if (!is.null(test.roc.obj)) {
      as.numeric(pROC::auc(test.roc.obj))
    } else {
      NA_real_
    }
    
    
    return(list(model.func, first.cm, model.result))
  } else {
    return(list(model.func, model.result))
  }
}



## train models using ROC as the performance metric
train.binary.model.func.with.ROC <- function(features, training.data, testing.data, classifier.name, seed.n, game.name, positive.class.name, evalute.metric, number.folds, number.repeats){
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  print(features)
  
  if (missing(evalute.metric)){
    evalute.metric <- "Kappa"
  }
  
  if (missing(number.folds)){
    number.folds <- 5
  }
  
  if (missing(number.repeats)){
    number.repeats <- 3
  }
  
  if (evalute.metric=="ROC"){
    # set up the tune
    classifier.fitControl <- trainControl(method = "repeatedcv",
                                          number = number.folds,
                                          repeats = number.repeats,
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE,## Estimate class probabilities
                                          ## Evaluate performance using 
                                          ## the following function
                                          summaryFunction = twoClassSummary ## for use ROC as metric
    )
  } else {
    # set up the tune
    classifier.fitControl <- trainControl(method = "repeatedcv",
                                          number = number.folds,
                                          repeats = number.repeats,
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE,## Estimate class probabilities
    )
  }
  
  # build the model
  set.seed(seed.n)
  model.func <- caret::train(class ~ ., 
                      data = training.dataset, 
                      method = classifier.name,
                      trControl = classifier.fitControl, 
                      tuneLength = 5,
                      preProcess = c("center", "scale"),
                      ## Specify which metric to optimize
                      metric = evalute.metric)
  
  ## calculate training metrics
  train.roc <- mean(model.func$resample$ROC)
  model.perf<- model.func$results
  best.tune.perf <- model.perf[!is.na(model.perf$ROC) & !is.nan(model.perf$ROC) & model.perf$ROC==train.roc, ]
  
  if (nrow(best.tune.perf)>1){
    best.tune.perf <- best.tune.perf[1, ]
  }
  
  model.paras <- ""
  for (col.n in 1:ncol(model.func$bestTune)) {
    col.name <- names(model.func$bestTune)[col.n]
    col.value <- as.character(model.func$bestTune[1, col.n])  
    if (model.paras == ""){
      model.paras <- paste(col.name, ": ", col.value, sep = "")
    } else {
      model.paras <- paste(model.paras, ", ", col.name, ": ", col.value, sep = "")
    }
  }
  
  model.result <- data.frame(Seed=seed.n)
  model.result$Game <- game.name
  model.result$Classifier <- classifier.name
  model.result$N.Predictors <- ncol(training.data)-1
  model.result$N.Final.Features <- length(features)
  model.result$Classifier <- classifier.name
  model.result <- cbind(model.result, best.tune.perf[, (ncol(model.func$bestTune)+1):ncol(best.tune.perf)])
  model.result$ROCMax <- max(model.func$resample$ROC)
  model.result$ROCMin <- min(model.func$resample$ROC)
  model.result$Final.Tune <- model.paras
  features.str <- as.character(paste(features, collapse = ","))
  model.result$Features <- features.str
  
  if (!missing(testing.data)){
    ## make prediction on the testing dataset
    testing.dataset.func <- subset(testing.data, select = train.features)
    pred.func <- predict(model.func, testing.dataset.func)
    first.cm <- confusionMatrix(data = pred.func, testing.dataset.func$class)
    
    model.result$Predict.Accuracy <- round(first.cm$overall["Accuracy"], 3)
    model.result$Predict.Kappa <- round(first.cm$overall["Kappa"], 3)
    by.class <- as.data.frame(t(first.cm$byClass))
    
    model.result$TP <- round(first.cm$table[1, 1], 3)
    model.result$TN <- round(first.cm$table[2, 2], 3)
    model.result$FP <- round(first.cm$table[1, 2], 3)
    model.result$FN <- round(first.cm$table[2, 1], 3)
    model.result$Predict.Sensi <- round(by.class$Sensitivity[1], 3)
    model.result$Predict.Speci <- round(by.class$Specificity[1], 3)
    model.result$Predict.Preci <- round(by.class$Precision[1], 3)
    model.result$Pred.Bal.Accu <- round(by.class$`Balanced Accuracy`[1], 3)
    
    ####--- draw ROC cure from testing data ----
    pred <- predict(model.func, newdata = testing.dataset.func, type = "prob")
    positive.class <- levels(testing.dataset.func$class)[1]
    
    test.roc.obj <- tryCatch({
      pROC::roc(
        response = testing.dataset.func$class,
        predictor = pred[[positive.class]],
        levels = rev(levels(testing.dataset.func$class)),
        direction = "<"
      )
    }, error = function(e) {
      NULL
    })
    
    model.result$Pred.ROC.AUC <- if (!is.null(test.roc.obj)) {
      as.numeric(pROC::auc(test.roc.obj))
    } else {
      NA_real_
    }
    
    if (classifier.name %in% c("svmLinear3", "PenalizedLDA"))
    {
      return(list(model.func, first.cm, model.result))
      #return(list(model.func, first.cm, model.result, roc.obj, roc.plot.title))
    } else {
      ## extract predicting probilities of the testing dataset
      pred.prob.df <- cbind(testing.dataset.func, pred.func, predict(model.func, testing.dataset.func, type = "prob"))
      return(list(model.func, first.cm, model.result, pred.prob.df))
      #return(list(model.func, first.cm, model.result, pred.prob.df, roc.obj, roc.plot.title))
    }
  } else {
    return(list(model.func, model.result))
  }
}

## train model function with game features to classify three groups
train.three.class.func <- function(features, training.data, testing.data, classifier.name, seed.n, game.name, cv.method, n.fold, n.repeats, evalute.metric){
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  print(features)
  
  if (missing(n.fold)){
    n.fold <- 5
  }
  
  if (missing(n.repeats)){
    n.repeats <- 3
  }
  
  if (missing(evalute.metric)){
    evalute.metric <- "Kappa"
  }
    
  # set up the tune
  if (cv.method=="repeatedcv"){
    classifier.fitControl <- trainControl(method = "repeatedcv",
                                          number = n.fold,
                                          repeats = n.repeats,
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE## Estimate class probabilities
    )
    print(paste("--------------Info: use repeated cross validation ----------------------------"))
  } else if (cv.method=="LOOCV"){
    classifier.fitControl <- trainControl(method = "LOOCV",
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE## Estimate class probabilities
    )
    print(paste("--------------Info: use leave one out cross validation ----------------------------"))
  } else {
    print(paste("Invalid method for cross validation:", cv.method))
    return()
  }

  # build the model
  set.seed(seed.n)

  if (classifier.name=="ranger"){
    model.func <- caret::train(class ~ ., 
                        data = training.dataset, 
                        method = classifier.name,
                        trControl = classifier.fitControl, 
                        tuneLength = 10,
                        preProcess = c("center", "scale"),
                        ## Specify which metric to optimize
                        metric = evalute.metric,
                        importance = "impurity")
  } else {
    model.func <- caret::train(class ~ ., 
                        data = training.dataset, 
                        method = classifier.name,
                        trControl = classifier.fitControl, 
                        tuneLength = 5,
                        preProcess = c("center", "scale"),
                        ## Specify which metric to optimize
                        metric = evalute.metric)  
  }
  
  #model.func
  #record the model performancy
  model.accuracy <- max((na.omit(model.func$results))[, "Accuracy"])
  best.accuracy.row <- subset(na.omit(model.func$results), Accuracy==model.accuracy)
  model.kappa <- best.accuracy.row[, "Kappa"]
  
  # print(paste("---------- Train the model using the Classifier: ", classifier.name, "Seed: ", seed.n, "pred.funcictors N: ", length(features), "Game data:", game.name, "Training Accuracy:", model.accuracy, "Training Kappa:", model.kappa ))
  
  # test the model with a new datasets
  testing.dataset.func <- subset(testing.data, select = train.features)
  pred.func <- predict(model.func, testing.dataset.func)
  cm.func <- confusionMatrix(data = pred.func, testing.dataset.func$class)
  print(cm.func)
  #print(rownames(testing.dataset.func))
  
  # summarize the performancy of the model to a matrix
  model.result <- summarize.three.class.model.result(seed.value= seed.n, 
                                                     game.name = game.name,
                                                     classifier.name =  classifier.name,
                                                     all.features.number = ncol(training.data)-1,
                                                     final.features.number = length(features),
                                                     best.trained.model = model.func,
                                                     first.cm = cm.func )
  
  if (classifier.name %in% c("svmLinear3", "PenalizedLDA"))
  {
    return(list(model.func, cm.func, model.result))
  } else {
    ## extract predicting probilities of the testing dataset
    pred.prob.df <- cbind(testing.dataset.func, pred.func, predict(model.func, testing.dataset.func, type = "prob"))
    return(list(model.func, cm.func, model.result, pred.prob.df))
  }
}

## train model function with game features to classify three groups
train.three.class.func.no.preprocessing <- function(features, training.data, testing.data, classifier.name, seed.n, game.name){
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  print(features)
  # set up the tune
  classifier.fitControl <- trainControl(method = "repeatedcv",
                                        number = 5,
                                        repeats = 3,
                                        savePredictions = T, # for ROC curve
                                        classProbs = TRUE## Estimate class probabilities
  )
  # build the model
  set.seed(seed.n)
  
  model.func <- caret::train(class ~ ., 
                      data = training.dataset, 
                      method = classifier.name,
                      trControl = classifier.fitControl, 
                      tuneLength = 5,
                      #preProcess = c("center", "scale"),
                      ## Specify which metric to optimize
                      metric = "Accuracy",
                      importance = "impurity")
  
  #model.func
  #record the model performancy
  model.accuracy <- max((na.omit(model.func$results))[, "Accuracy"])
  best.accuracy.row <- subset(na.omit(model.func$results), Accuracy==model.accuracy)
  model.kappa <- best.accuracy.row[, "Kappa"]
  
  # print(paste("---------- Train the model using the Classifier: ", classifier.name, "Seed: ", seed.n, "pred.funcictors N: ", length(features), "Game data:", game.name, "Training Accuracy:", model.accuracy, "Training Kappa:", model.kappa ))
  
  # test the model with a new datasets
  testing.dataset.func <- subset(testing.data, select = train.features)
  pred.func <- predict(model.func, testing.dataset.func)
  cm.func <- confusionMatrix(data = pred.func, testing.dataset.func$class)
  print(cm.func)
  #print(rownames(testing.dataset.func))
  
  # summarize the performancy of the model to a matrix
  model.result <- summarize.three.class.model.result(seed.value= seed.n, 
                                                     game.name = game.name,
                                                     classifier.name =  classifier.name,
                                                     all.features.number = ncol(training.data)-1,
                                                     final.features.number = length(features),
                                                     best.trained.model = model.func,
                                                     first.cm = cm.func )
  
  ## extract predicting probilities of the testing dataset
  pred.prob.df <- cbind(testing.dataset.func, pred.func, predict(model.func, testing.dataset.func, type = "prob"))
  return(list(model.func, cm.func, model.result, pred.prob.df))
}


## summarize the performance of model that classifys three groups
summarize.three.class.model.result <- function(seed.value, game.name, classifier.name, all.features.number, final.features.number, best.trained.model, first.cm){
  
  
  train.cv.accuracy.max <- round(max(best.trained.model$resample[, "Accuracy"]), 3)
  train.cv.accuracy.min <- round(min(best.trained.model$resample[, "Accuracy"]), 3)
  train.cv.kappa.max <- round(max(best.trained.model$resample[, "Kappa"]), 3)
  train.cv.kappa.min <- round(min(best.trained.model$resample[, "Kappa"]), 3)
  
  train.highest.accuracy.no.round <- max(best.trained.model$results$Accuracy)
  best.accuracy.row <- subset(best.trained.model$results, Accuracy==train.highest.accuracy.no.round)
  print(best.accuracy.row)
  train.kappa.value <- round(best.accuracy.row$Kappa[1], 3)
  train.highest.accuracy <- round(train.highest.accuracy.no.round, 3)
  predict.accuracy <- round(first.cm$overall["Accuracy"], 3)
  predict.kappa <- round(first.cm$overall["Kappa"], 3)
  
  # true.posi <- round(first.cm$table[1, 1], 3)
  # true.nega <- round(first.cm$table[2, 2], 3)
  # false.posi <- round(first.cm$table[1, 2], 3)
  # false.nega <- round(first.cm$table[2, 1], 3)
  # sensi <- round(true.posi/(true.posi+false.nega), 3)
  # speci <- round(true.nega/(true.nega+false.posi), 3)
  # preci <- round(true.posi/(true.posi+false.posi), 3)
  # balanced_accu <- round((sensi+speci)*0.5, 3)
  
  final.result.row <- data.frame(
    seed.value, 
    game.name, 
    classifier.name, 
    all.features.number, 
    final.features.number,
    train.highest.accuracy,
    train.cv.accuracy.max,
    train.cv.accuracy.min,
    train.kappa.value,
    train.cv.kappa.max,
    train.cv.kappa.min,
    predict.accuracy,
    predict.kappa
  )
  names(final.result.row) <- c("Seed", "Game", "Classifier", "N Predictors", "Final Predictors", 
                               "Train Accuracy", "CV Train Accuracy Max", "CV Train Accuracy Min",
                               "Train Kappa", "CV Train Kappa Max", "CV Train Kappa Min",
                               "Predict Accuracy", "Predict Kappa")
  
  cm.by.class <-as.data.frame(first.cm$byClass)
  cm.by.class$Class <- substr(rownames(cm.by.class), 7, 100)
  #print(cm.by.class)
  
  cm.by.class.row <-convert.data.frame.to.row(df=cm.by.class, selected.vars = c("Balanced Accuracy"), label.var = "Class")
  final.result.row <- cbind(final.result.row, cm.by.class.row)
  
  # for(n.class in 1:nrow(first.cm$byClass)){
  #   final.result.row <- cbind(final.result.row, c(first.cm$byClass[n.class, "Balanced Accuracy"]))
  #   names(final.result.row)[ncol(final.result.row)] <- paste("Balanced Accuracy", n.class)
  # }
  # 
  model.paras <- ""
  for (col.n in 1:ncol(best.trained.model$bestTune)) {
    col.name <- names(best.trained.model$bestTune)[col.n]
    col.value <- as.character(best.trained.model$bestTune[1, col.n])
    if (model.paras == ""){
      model.paras <- paste(col.name, ": ", col.value, sep = "")
    } else {
      model.paras <- paste(model.paras, ", ", col.name, ": ", col.value, sep = "")
    }
  }
  final.result.row$BestTune <- model.paras
  
  # names(final.result.row) <- c("Seed", "Game", "Classifier", "N Predictors", "Final Predictors", 
  #                              "Train Accuracy", "CV Train Accuracy Max", "CV Train Accuracy Min",
  #                              "Train Kappa", "CV Train Kappa Max", "CV Train Kappa Min",
  #                              "Predict Accuracy", "Predict Kappa",
  #                              "Balanced Accuracy 1", "Balanced Accuracy 2", "Balanced Accuracy 3", "Best Tune")
  
  return(final.result.row)
}

### convert a data frame to one row
## df=
# Balanced Accuracy    Class
#      0.7111111      Control
#      0.7428181      NoPNP
#      0.1000000      MildPNP
#      0.2000000      PNP
## selected.vars = c("Balanced Accuracy")
## label.var = "Class"
## returns a row of data frame back:
# Balanced Accuracy  Control Balanced Accuracy  NoPNP Balanced Accuracy  MildPNP Balanced Accuracy  PNP
#  0.7111111                0.7428181                  0.5834697              0.7222222
convert.data.frame.to.row <- function(df, selected.vars, label.var){
  df <- subset(df, select=c(label.var, selected.vars))
  vars.row.df <- c()
  for (n.var in 1:length(selected.vars)) {
    var.row <- df[[selected.vars[n.var]]]
    var.row.df <- as.data.frame(t(var.row))
    names(var.row.df) <- paste(selected.vars[n.var], df[[label.var]], sep = "")
    if (length(vars.row.df)==0){
      vars.row.df <- var.row.df
    } else {
      vars.row.df <- cbind(vars.row.df, var.row.df)
    }
  }
  return(vars.row.df)
}


### export the validation result of each time cross-validation from a trained model using caret library
### @fit.model: the returned object from caret train() function
### @class.label.levels: the levels of the class label
### returns 1: A data frame will be returned that contains following columns:
### Resample  N  Accuracy      Kappa AccuracyLower AccuracyUpper AccuracyNull AccuracyPValue McnemarPValue BalancedAccuracyByClass Class
### returns 2: a box plot showing the range of balanced accuracy by class
get.model.cross.validation.results <- function(fit.model, class.label.levels){
  m.font.size <- 14
  m.theme1 <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                    plot.title = element_text(size = m.font.size*1.2, face="bold"),
                    axis.text.y = element_text(size = m.font.size, color = "black"),
                    axis.title.y = element_text(size = m.font.size, color = "black"),
                    axis.text.x =element_text(size = m.font.size, color = "black"),
                    axis.title.x = element_text(size = m.font.size, color = "black"),
                    legend.text = element_text(size = m.font.size, color = "black"),
                    panel.grid.major.x = element_line(colour = "#e1e1e1"), # add horizontal grid
                    panel.grid.major.y = element_line(colour = "#e1e1e1"), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_rect(fill = "white"), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "none")
  
  ##-- export predictions with the best tune paras --------
  model.best.tunes <- fit.model$bestTune
  best.tune.preds <- as.data.frame(fit.model$pred)
  for (n.tune.para in names(model.best.tunes)) {
    n.tune.para.value <- model.best.tunes[1, n.tune.para]
    best.tune.preds <- best.tune.preds[best.tune.preds[[n.tune.para]]==n.tune.para.value, ]
  }
  
  library(pROC)
  multi.roc <- multiclass.roc(best.tune.preds$obs, best.tune.preds[, class.label.levels])
  overall.auc <- auc(multi.roc)
  print(paste("-------- overall AUC=", overall.auc, "------------------"))
  
  ##-- calculate predictive accuracy by each fold/repeat of the CV --------
  cv.results <- data.frame()
  for (n.cv in unique(best.tune.preds$Resample)) {
    per.cv.preds <- subset(best.tune.preds, Resample==n.cv)
    per.cv.cm <- confusionMatrix(per.cv.preds$obs, per.cv.preds$pred)
    per.cv.cm.by.class <- as.data.frame(per.cv.cm$byClass)
    per.cv.results <- data.frame(Resample=n.cv, N=nrow(per.cv.preds), t(per.cv.cm$overall), BalancedAccuracyByClass= per.cv.cm.by.class$`Balanced Accuracy`, Class=substr(rownames(per.cv.cm.by.class), 8, 100))
    cv.results <- rbind(cv.results, per.cv.results)
  }
  cv.results$Class <- factor(cv.results$Class, levels = class.label.levels)
  cv.results$OverallROCAUC <- overall.auc
  
  fig.m <- ggplot(data = cv.results, aes(x=Class, y=BalancedAccuracyByClass))+
    geom_boxplot()+
    ylab(label = "Balanced Accuracy")+
    scale_y_continuous(limits = c(0.4, 1), breaks = seq(0.4, 1, 0.2))+
    m.theme1
  return(list(cv.results, fig.m))
}


### export the validation result of each time cross-validation from a trained model using caret library
### @fit.model: the returned object from caret train() function
### @class.label.levels: the levels of the class label
### returns 1: A data frame will be returned that contains following columns:
### Resample  N  Accuracy      Kappa AccuracyLower AccuracyUpper AccuracyNull AccuracyPValue McnemarPValue BalancedAccuracyByClass Class
### returns 2: a box plot showing the range of balanced accuracy by class
get.simple.model.cross.validation.results <- function(fit.model, class.label.levels){
  #-- export predictions with the best tune paras --------
  model.best.tunes <- fit.model$bestTune
  best.tune.preds <- as.data.frame(fit.model$pred)
  for (n.tune.para in names(model.best.tunes)) {
    n.tune.para.value <- model.best.tunes[1, n.tune.para]
    best.tune.preds <- best.tune.preds[best.tune.preds[[n.tune.para]]==n.tune.para.value, ]
  }
  # best.tune.preds
  
  train.accuracy.mean <- mean(fit.model$resample$Accuracy)
  train.accuracy.max <- max(fit.model$resample$Accuracy)
  train.accuracy.min <- min(fit.model$resample$Accuracy)
  
  train.kappa.mean <- mean(fit.model$resample$Kappa)
  train.kappa.max <- max(fit.model$resample$Kappa)
  train.kappa.min <- min(fit.model$resample$Kappa)
  
  library(pROC)
  multi.roc <- multiclass.roc(best.tune.preds$obs, best.tune.preds[, class.label.levels])
  overall.auc <- auc(multi.roc)
  print(paste("-------- overall AUC=", overall.auc, "------------------"))
  
##-- calculate predictive accuracy by each fold/repeat of the CV --------
  cv.results <- data.frame(AccMean=train.accuracy.mean, AccMax=train.accuracy.max, AccMin=train.accuracy.min,
                           KappaMean=train.kappa.mean, KappaMax=train.kappa.max, KappaMin=train.kappa.min, AUC=overall.auc)
  return(cv.results)
}

train.multiple.classification.model <- function(features, training.data, testing.data, classifier.name, seed.n, game.name, cv.method, n.fold, n.repeats, evalute.metric){
  train.features <- c(features, "class")
  training.dataset <- subset(training.data, select = train.features)
  print(features)
  
  no.testing.required <- F
  if (missing(testing.data)){
    print("!!------ Warning: no testing dataset was provided, train models with Cross-Validation only!!!-----")
    no.testing.required <- T
  }
  
  if (missing(n.fold)){
    n.fold <- 5
  }
  
  if (missing(n.repeats)){
    n.repeats <- 3
  }
  
  if (missing(evalute.metric)){
    evalute.metric <- "Kappa"
  }
  
  # set up the tune
  if (cv.method=="repeatedcv"){
    classifier.fitControl <- trainControl(method = "repeatedcv",
                                          number = n.fold,
                                          repeats = n.repeats,
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE## Estimate class probabilities
    )
    print(paste("--------------Info: use repeated cross validation ----------------------------"))
  } else if (cv.method=="LOOCV"){
    classifier.fitControl <- trainControl(method = "LOOCV",
                                          savePredictions = T, # for ROC curve
                                          classProbs = TRUE## Estimate class probabilities
    )
    print(paste("--------------Info: use leave one out cross validation ----------------------------"))
  } else {
    print(paste("Invalid method for cross validation:", cv.method))
    return()
  }
  
  # build the model
  set.seed(seed.n)
  model.func <- caret::train(class ~ ., 
                      data = training.dataset, 
                      method = classifier.name,
                      trControl = classifier.fitControl, 
                      tuneLength = 5,
                      preProcess = c("center", "scale"),
                      ## Specify which metric to optimize
                      metric = evalute.metric)  
  #model.func
  #record the model performancy
  model.accuracy <- max((na.omit(model.func$results))[, "Accuracy"])
  best.accuracy.row <- subset(na.omit(model.func$results), Accuracy==model.accuracy)
  model.kappa <- best.accuracy.row[, "Kappa"]
  
  if (no.testing.required){
    ## summary the training performance only
    model.summary <- get.simple.model.cross.validation.results(model.func, levels(training.dataset$class))
    return(list(model.func, model.summary))
    
    # model.summary <- get.model.cross.validation.results(model.func, levels(training.dataset$class))
    # return(list(model.func, model.summary[[1]], model.summary[[2]]))
  } else {
    ## test the model on the testing dataset
    # test the model with a new datasets
    testing.dataset.func <- subset(testing.data, select = train.features)
    pred.func <- predict(model.func, testing.dataset.func)
    cm.func <- confusionMatrix(data = pred.func, testing.dataset.func$class)
    print(cm.func)
    
    # summarize the performancy of the model to a matrix
    model.result <- summarize.three.class.model.result(seed.value= seed.n, 
                                                       game.name = game.name,
                                                       classifier.name =  classifier.name,
                                                       all.features.number = ncol(training.data)-1,
                                                       final.features.number = length(features),
                                                       best.trained.model = model.func,
                                                       first.cm = cm.func )
    
    if (classifier.name %in% c("svmLinear3", "PenalizedLDA"))
    {
      return(list(model.func, cm.func, model.result))
    } else {
      ## extract predicting probilities of the testing dataset
      pred.prob.df <- cbind(testing.dataset.func, pred.func, predict(model.func, testing.dataset.func, type = "prob"))
      return(list(model.func, cm.func, model.result, pred.prob.df))
    }
  }
}
