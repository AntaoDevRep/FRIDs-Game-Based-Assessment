# a script to remove the high correlated attributes from a dataframe


preprocess.features <- function(features.table, corr.cutoff = 0.75){
  library(caret)
  
  # -----------------------------
  # 1. convert non-numeric columns to numeric
  # -----------------------------
  non.numeric.cols <- c()
  
  for (col_n in 1:ncol(features.table)) {
    if (!is.numeric(features.table[, col_n])) {
      if (is.character(features.table[, col_n])) {
        features.table[, col_n] <- as.numeric(factor(features.table[, col_n]))
      } else if (is.factor(features.table[, col_n])) {
        features.table[, col_n] <- as.numeric(features.table[, col_n])
      } else {
        features.table[, col_n] <- as.numeric(features.table[, col_n])
      }
      non.numeric.cols <- c(non.numeric.cols, names(features.table)[col_n])
    }
  }
  
  if (length(non.numeric.cols) > 0) {
    print(non.numeric.cols)
    print(paste("------ Convert", length(non.numeric.cols), "variables to numeric vars --------"))
  }
  
  # -----------------------------
  # 2. remove all-zero / constant columns
  # -----------------------------
  select_cols <- c()
  all.zero.features <- c()
  same.values.features <- c()
  
  for (col_n in 1:ncol(features.table)) {
    col_name <- names(features.table)[col_n]
    col_data <- features.table[, col_n]
    
    # remove NA before checking
    col_data_no_na <- col_data[!is.na(col_data)]
    
    if (length(col_data_no_na) == 0) {
      same.values.features <- c(same.values.features, col_name)
    } else if (all(col_data_no_na == 0)) {
      all.zero.features <- c(all.zero.features, col_name)
    } else if (length(unique(col_data_no_na)) == 1) {
      same.values.features <- c(same.values.features, col_name)
    } else {
      select_cols <- c(select_cols, col_name)
    }
  }
  
  if (length(all.zero.features) > 0) {
    print(all.zero.features)
    print(paste("-------------------- Remove", length(all.zero.features), "variables with all zero value ----------"))
  }
  
  if (length(same.values.features) > 0) {
    print(same.values.features)
    print(paste("-------------------- Remove", length(same.values.features), "variables with same values ----------"))
  }
  
  features.table <- subset(features.table, select = select_cols)
  
  # -----------------------------
  # 3. remove near-zero variance columns
  # -----------------------------
  cols.zero.var <- nearZeroVar(features.table)
  
  if (length(cols.zero.var) > 0) {
    print(names(features.table)[cols.zero.var])
    print(paste("------------------ delete", length(cols.zero.var), "features with near zero variances -------------------"))
    features.table <- features.table[, -cols.zero.var, drop = FALSE]
  } else {
    print("no columns with near zero variance were detected!")
  }
  
  # if too few columns left, return directly
  if (ncol(features.table) <= 1) {
    print("No correlation / collinearity filtering needed.")
    return(features.table)
  }
  
  # -----------------------------
  # 4. remove highly correlated columns
  # -----------------------------
  correlationMatrix <- cor(features.table, use = "pairwise.complete.obs")
  highlyCorrelated <- findCorrelation(correlationMatrix, cutoff = corr.cutoff)
  
  if (length(highlyCorrelated) > 0) {
    #print(names(features.table)[highlyCorrelated])
    print(paste("high correlated attributes:", length(highlyCorrelated),
                "cutoff:", corr.cutoff,
                "less correlated attributes:", ncol(features.table) - length(highlyCorrelated)))
    features.table <- features.table[, -highlyCorrelated, drop = FALSE]
  } else {
    print(paste("No highly correlated attributes detected. Cutoff =", corr.cutoff))
  }
  
  # if too few columns left, return directly
  if (ncol(features.table) <= 1) {
    print("No linear-combination filtering needed.")
    return(features.table)
  }
  
  # -----------------------------
  # 5. remove collinear / linear combination columns
  # -----------------------------
  linear.combo.info <- findLinearCombos(features.table)
  
  if (!is.null(linear.combo.info$remove) && length(linear.combo.info$remove) > 0) {
    print(names(features.table)[linear.combo.info$remove])
    print(paste("------------------ delete", length(linear.combo.info$remove),
                "features with linear dependency / collinearity -------------------"))
    features.table <- features.table[, -linear.combo.info$remove, drop = FALSE]
  } else {
    print("No linear-combination features were detected!")
  }
  
  return(features.table)
}



########## public function to remove high correlated attributes 
# attr.table: a data.frame only contains all attributes, no class labels
# cut.off: attributes with correlation value higher than this cut.off will be removed
# return: a data.frame only contains less correlated attributes, no class labels 
remove.correlated.attributes <- function(attr.table, cut.off) {
  set.seed(1234)
  library(caret)
  # load the data
  training.data <- attr.table
  # calculate correlation matrix
  correlationMatrix <- cor(training.data)
  # summarize the correlation matrix
  #print(correlationMatrix)
  # find attributes that are highly corrected (ideally >0.75)
  highlyCorrelated <- findCorrelation(correlationMatrix, cutoff=cut.off)
  # print indexes of highly correlated attributes
  #print(highlyCorrelated)

  # remove highly correlated attributes
  finalData <- training.data[-highlyCorrelated]
  print(paste("high correlated attributes: ", length(highlyCorrelated), " cutoff: ",  cut.off, " less correlated attributes ", ncol(finalData)))
  #str(finalData)
  return(finalData)
}



## for classification models
select.important.attributes <- function(m.seed, m.train.data, m.train.method,
                                        select.attr.count, importance.figure.save.path) {
  set.seed(m.seed)
  control <- trainControl(method = "repeatedcv", number = 5, repeats = 3)
  
  model <- tryCatch({
    if (m.train.method == "ranger") {
      caret::train(
        class ~ .,
        data = m.train.data,
        method = m.train.method,
        preProcess = c("center", "scale"),
        trControl = control,
        importance = "impurity"
      )
    } else {
      caret::train(
        class ~ .,
        data = m.train.data,
        method = m.train.method,
        preProcess = c("center", "scale"),
        trControl = control
      )
    }
  }, error = function(e) {
    message("Feature ranking failed for method ", m.train.method, ": ", conditionMessage(e))
    return(NULL)
  })
  
  if (is.null(model)) {
    return(list(
      data.frame(attribute = character(0)),
      data.frame(),
      NULL
    ))
  }
  
  importance <- varImp(model, scale = FALSE)
  importance.figure.ggplot <- ggplot(importance, top = select.attr.count)
  
  data <- data.frame(importance$importance)
  data$attribute <- rownames(data)
  
  data.sorted <- data[order(-data[, 1]), ]
  selected.features <- head(data.sorted, select.attr.count)
  
  list(selected.features, data.sorted, importance.figure.ggplot)
}

########## public function to use Lasso Regression to select features 
# attr.table: a data.frame contains all attributes and class labels
# Important: the column name of the class labels should be "class"
# return: a vector that contains the name of the significant features
select.features.using.lasso.regression <- function(data, label.position){
  all.labels.matrix <- as.matrix(data[label.position])
  all.features.matrix <- as.matrix(data[-label.position])
  set.seed(1234)
  cvfit = cv.glmnet(all.features.matrix, all.labels.matrix, family = "binomial", type.measure = "class")
  
  plot(cvfit)
  cvfit$lambda.min
  cvfit$lambda.1se
  
  coef(cvfit, s=cvfit$lambda.1se)
  coef(cvfit, s=cvfit$lambda.min)
  
  # selected.feature.varsglmnet = c("car.move.error.lfhp", "under.ideal.area.time.rflp", "in.ideal.area.time.rfhp", "catched.apples.count.lfg1",
  #            "under.ideal.area.time.lfg3", "catched.apples.count.rfg2", "car.move.error.rfg3", "appleCollected2",
  #            "carMoveError2", "appleCollected3",  "finalDistance3", "finalDistance9", 
  #            "appleCollected10", "anticipationTime11", "preGra11", "appleCollected12"  )
  
  lambda.min.coef <- coef(cvfit, s=cvfit$lambda.min)
  lambda.min.coef.values <- lambda.min.coef[, 1]
  selected.feature.varsglmnet <- c()
  for(n in 2: length(lambda.min.coef.values)){
    value <- lambda.min.coef.values[n]
    if (value != 0){
      print(value)
      print(names(lambda.min.coef.values)[n])
      selected.feature.varsglmnet <- c(selected.feature.varsglmnet, names(lambda.min.coef.values)[n])
    }
  }
  return(selected.feature.varsglmnet)
}


## for classification models
select.important.attributes.without.modeling <- function(m.seed, train.data, select.attr.count, importance.figure.save.path){
  result <- list()
  ######### Rank Features By Importance with knn model #########
  set.seed(m.seed)
  # prepare training scheme
  control <- trainControl(method="repeatedcv", number=5, repeats=3)
  # train the model
  
  if (train.method=="ranger"){
    model <- caret::train(class~., data= train.data , preProcess=c("center", "scale"), trControl=control,
                   importance = "impurity")
  } else {
    model <- caret::train(class~., data= train.data , preProcess=c("center", "scale"), trControl=control)
  }
  
  # estimate variable importance
  importance <- varImp(model, scale=FALSE)
  
  # importance.table <- data.frame(importance$importance)
  # names(importance.table)[1] <- "imp"
  # importance.over.25 <- subset(importance.table, imp>25) 
  # n.importance.over.25 <- nrow(importance.over.25)
  # 
  # if (n.importance.over.25 > select.attr.count){
  #   print(paste(n.importance.over.25, "features have importance over 25%, reduce the number to ", select.attr.count))
  #   n.importance.over.25 <- select.attr.count
  # }
  
  
  # summarize importance
  #print(importance)
  # plot importance
  importance.figure <- plot(importance, top = select.attr.count, main=paste("Model:", as.character(train.method), select.attr.count, "features"),  ylab="Feature")
  png(file=importance.figure.save.path, width = 3600, height = 3600, res = 300)
  print(importance.figure)
  dev.off()
  
  importance.figure.ggplot <- ggplot(importance, top = select.attr.count)
  
  data <- data.frame(importance$importance)
  data$attribute <- rownames(data)
  
  print("Features? importance")
  print(data[1:50, ])
  #Note that the negative sign (-) in front of the column name (df$sales) is applied to 
  #execute the sort in descending order. You can also use the decreasing argument, as in the sort() function.
  data.sorted <- data[order( -data[, 1]), ] 
  #data.sorted
  print("Features sorted by the importance")
  print(data.sorted[1:50, ])
  
  selected.features <- data.sorted[1:select.attr.count, ]
  result <- list(selected.features, data.sorted, importance.figure, importance.figure.ggplot)
  return(result)
  
}


## for regression models, be sure the last column is the response with name "output"
select.important.attributes.for.regression <- function(m.seed, train.data, train.method, select.attr.count, importance.figure.save.path){
  result <- list()
  ######### Rank Features By Importance with knn model #########
  # prepare training scheme
  control <- trainControl(method="repeatedcv", number=5, repeats=3)
  # train the model
  set.seed(m.seed)
  model <- caret::train(output~., data= train.data , method=train.method, preProcess=c("center", "scale"), trControl=control)
  # estimate variable importance
  importance <- varImp(model, scale=FALSE)
  
  # importance.table <- data.frame(importance$importance)
  # names(importance.table)[1] <- "imp"
  # importance.over.25 <- subset(importance.table, imp>25) 
  # n.importance.over.25 <- nrow(importance.over.25)
  # 
  # if (n.importance.over.25 > select.attr.count){
  #   print(paste(n.importance.over.25, "features have importance over 25%, reduce the number to ", select.attr.count))
  #   n.importance.over.25 <- select.attr.count
  # }
  
  
  # summarize importance
  #print(importance)
  # plot importance
  importance.figure <- plot(importance, top = select.attr.count, main=paste("Model:", as.character(train.method), select.attr.count, "features"),  ylab="Feature")
  png(file=importance.figure.save.path, width = 3600, height = 3600, res = 300)
  print(importance.figure)
  dev.off()
  
  importance.figure.ggplot <- ggplot(importance, top = select.attr.count)
  
  data <- data.frame(importance$importance)
  data$attribute <- rownames(data)
  
  print("Features? importance")
  print(data[1:50, ])
  #Note that the negative sign (-) in front of the column name (df$sales) is applied to 
  #execute the sort in descending order. You can also use the decreasing argument, as in the sort() function.
  data.sorted <- data[order( -data[, 1]), ] 
  #data.sorted
  print("Features sorted by the importance")
  print(data.sorted[1:50, ])
  
  selected.features <- data.sorted[1:select.attr.count, ]
  result <- list(selected.features, data.sorted, importance.figure, importance.figure.ggplot)
  return(result)
  
}


### A function to filter out features who has complete zero values, zero variances or high correlation cofficients between them
# my.features.table should be data frame with a class label (factor) located in the last column
# my.corr.cutoff is the threshold to remove high correlated features
filter.features <- function(my.features.table, my.corr.cutoff){
  # remove columns which are complete zeros
  select_cols <- c()
  for(col_n in 1: ncol(my.features.table)){
    col_name <- names(my.features.table)[col_n]
    if (all(my.features.table[, col_n] == 0)){
      print(paste("delete the column that have completely zeros ", col_name))
    } else {
      select_cols <- c(select_cols, col_name)
    }
  }
  nonzero.my.features.table <- subset(my.features.table, select = select_cols)
  my.features.table <- nonzero.my.features.table
  
  # remove columns with zero or near zero variance
  ## check column complete zeros or zero variances
  cols.zero.var <- nearZeroVar(my.features.table)
  if (length(cols.zero.var) > 0){
    featuresNearZeroVar <- my.features.table[, -cols.zero.var]
    print(paste("------------------ delete", ncol(my.features.table)-ncol(featuresNearZeroVar), "features with near zero variances -------------------"))
    print(names(my.features.table)[cols.zero.var])
    my.features.table <- featuresNearZeroVar
  } else {
    print("no columns with near zero variance were detected!")
  }
  
  # remove other insignificant columns
  #my.features.table <- subset(my.features.table, select=-c(restarts1R, collisions9L))
  
  ################## 4 remove high correlated features ###################################################
  attr.table <- my.features.table[, 1: (ncol(my.features.table)-1)]
  #source(My.Feature.Selection.Helper)
  my.less.correlated.features <- remove.correlated.attributes(attr.table, my.corr.cutoff)
  # add class labels back to the data frame
  my.less.correlated.features <- cbind(my.less.correlated.features, my.features.table$class)
  names(my.less.correlated.features)[ncol(my.less.correlated.features)] <- "class"
  
  return(my.less.correlated.features)
}


### A function to filter out features who has complete zero values, zero variances or high correlation cofficients between them
# my.features.table should be data frame with a regression label (numeric) located in the last column
# my.corr.cutoff is the threshold to remove high correlated features
filter.features.for.regression <- function(my.features.table, my.corr.cutoff){
  # remove columns which are complete zeros
  select_cols <- c()
  for(col_n in 1: ncol(my.features.table)){
    col_name <- names(my.features.table)[col_n]
    if (all(my.features.table[, col_n] == 0)){
      print(paste("delete the whole zero column ", col_name))
    } else {
      select_cols <- c(select_cols, col_name)
    }
  }
  nonzero.my.features.table <- subset(my.features.table, select = select_cols)
  my.features.table <- nonzero.my.features.table
  
  # remove columns with zero or near zero variance
  ## check column complete zeros or zero variances
  cols.zero.var <- nearZeroVar(my.features.table)
  if (length(cols.zero.var) > 0){
    featuresNearZeroVar <- my.features.table[, -cols.zero.var]
    print(paste("------------------ delete", ncol(my.features.table)-ncol(featuresNearZeroVar), "features with near zero variances -------------------"))
    print(names(my.features.table)[cols.zero.var])
    my.features.table <- featuresNearZeroVar
  } else {
    print("no columns with near zero variance were detected!")
  }
  
  # remove other insignificant columns
  #my.features.table <- subset(my.features.table, select=-c(restarts1R, collisions9L))
  
  ################## 4 remove high correlated features ###################################################
  attr.table <- my.features.table[, 1: (ncol(my.features.table)-1)]
  #source(My.Feature.Selection.Helper)
  my.less.correlated.features <- remove.correlated.attributes(attr.table, my.corr.cutoff)
  # add class labels back to the data frame
  my.less.correlated.features <- cbind(my.less.correlated.features, my.features.table[, ncol(my.features.table)])
  names(my.less.correlated.features)[ncol(my.less.correlated.features)] <- "output"
  
  return(my.less.correlated.features)
}


### select features using Recursive Feature Elimination (RFE) 
select.features.RFE.regression <- function(seed, feature.lengths, trainX, trainY, control.funcs, overview.fig.path){
  set.seed(seed)
  if (control.funcs=="caretFuncs"){
    ctrl <- rfeControl(functions = caretFuncs,
                       method = "repeatedcv",
                       repeats = 10,
                       verbose = FALSE)
  } else if (control.funcs=="rfFuncs"){
    ctrl <- rfeControl(functions = rfFuncs,
                       method = "repeatedcv",
                       repeats = 10,
                       verbose = FALSE)
  } else if (control.funcs=="gamFuncs"){
    ctrl <- rfeControl(functions = gamFuncs,
                       method = "repeatedcv",
                       repeats = 10,
                       verbose = FALSE)
  } else {
    ctrl <- rfeControl(functions = lmFuncs,
                       method = "repeatedcv",
                       repeats = 10,
                       verbose = FALSE)
  }
  
  lmProfile <- rfe(trainX, trainY,
                   sizes = feature.lengths,
                   rfeControl = ctrl)
  print(lmProfile)
  
  jpeg(file=overview.fig.path)
  trellis.par.set(caretTheme())
  print(plot(lmProfile, type = c("g", "o"), width = 3600, height = 3600, res = 300))
  dev.off()
  print(paste("select", length(lmProfile$optVariables), "features using RFE:", lmProfile$optVariables ))
  return(list(features=lmProfile$optVariables, model=lmProfile$fit))
}


### select features according to the correlation to the response variable (Y)
select.y.correlated.features.regression <- function(predictors.df, outputs, output.var.name, corr.fig.save.path){
  test.results <- c()
  for (predictor.n in 1:ncol(predictors.df)) {
    predictor.name <- names(predictors.df)[predictor.n]
    predictors <- predictors.df[, predictor.n]
    if (!is.numeric(predictors)){
      if (is.character(predictors)){
        predictors <- as.numeric(factor(predictors))
        print(paste(predictor.name, "converted from character to numeric variable"))
      } else if (is.factor(predictors)){
        predictors <- as.numeric(predictors)
        print(paste(predictor.name, "converted from factor to numeric variable"))
      } else {
        print(paste("Error: invalid variable type ", predictor.name, typeof(predictors)) )
      }
    }
    
    corr.test.data <-data.frame(x=predictors, y=outputs)
    
    predictors.distribution.test <- shapiro.test(predictors)
    outputs.distribution.test <- shapiro.test(outputs)
    if (predictors.distribution.test$p.value > 0.05 & outputs.distribution.test$p.value > 0.05){
      use.test <- "pearson"
    } else {
      use.test <- "kendall"
    }
    test.result <- cor.test(corr.test.data$x, corr.test.data$y, method=use.test)  
    if (is.na(corr.fig.save.path) || corr.fig.save.path==""){
      
    } else {
      if (test.result$p.value < 0.05){
        corr.fig <- ggscatter(corr.test.data, x = "x", y = "y", 
                              add = "reg.line", conf.int = TRUE, 
                              cor.coef = TRUE, cor.method = use.test,
                              xlab = predictor.name, ylab = output.var.name)
        ggsave(filename = paste(output.var.name, "vs", predictor.name, ".jpeg", sep = ""), path = corr.fig.save.path,
               plot = corr.fig, width = 16, height = 16, units = "cm")
      }
    }
    report <- c(predictor.name, output.var.name, test.result$statistic, test.result$p.value, convert.p.value.to.signif(test.result$p.value), convert.correlation.to.levels(test.result$estimate), test.result$estimate, test.result$method)
    if (length(test.results)==0){
      test.results <- report
    } else {
      test.results <- rbind(test.results, report)
    }
  }
  test.results <- as.data.frame(test.results)
  names(test.results) <- c("input", "output", "statistic", "p.value", "signif", "correlation", "estimate", "method")
  test.results$abs.estimate <- sapply(as.numeric(test.results$estimate), abs)
  test.results.sorted <- test.results[order(test.results$p.value, test.results$abs.estimate), ]
  test.results.save.path <- paste(corr.fig.save.path, output.var.name, "_correlation_test_result.xlsx", sep = "")
  write.xlsx(test.results.sorted, file = test.results.save.path, append = F)
  print(paste(output.var.name, "correlation test results were saved in", test.results.save.path))
  candidate.features <- subset(test.results.sorted, signif != "ns")$input
  return(list(candidate.features, test.results.sorted))
}















###########################################
########## Untested methods ...
# 
# ######### select the important features using fscaret library #########
# # install fscaret with suggested settings
# #install.packages("fscaret", dependencies = c("Depends", "Suggests")) 
# library(fscaret)
# fscaret.data <- lessCorrelatedData
# 
# # divide the datasets to training and testing sets
# set.seed(1234)
# partitionRule <- createDataPartition(fscaret.data$class, p=0.8, list=F)
# trainingSet <- fscaret.data[partitionRule, ]
# testingSet <- fscaret.data[-partitionRule, ]
# dim(trainingSet)
# dim(testingSet)
# 
# fsModels <- c("glm", "gbm", "treebag", "ridge", "lasso")
# myFS <- fscaret(trainingSet, testingSet, myTimeLimit =  40, preprocessData =TRUE, Used.funcRegPred = fsModels,
#                 with.labels = TRUE, supress.output = FALSE, no.cores=2)
# 
# myFS
# 
# 
# 
# 
# ######### select the important features using Boruta library #########
# library(Boruta)
# boruta.data <- selected.data
# boruta <- Boruta(class ~., data=boruta.data, doTrace = 2, maxRuns = 500)
# print(boruta)
# plot(boruta, las = 2, cex.axis = 0.7)
# 
# boruta_signif <- getSelectedAttributes(boruta, withTentative = TRUE)
# print(boruta_signif)  
# 
# # add class label
# boruta_signif <- c(boruta_signif, "class")
# print(boruta_signif)  
# 
# boruta.selected.data <- subset(lessCorrelatedData, select = boruta_signif)
# str(boruta.selected.data)