
## find the index of the column where the group labels are saved, e.g. with column name "Class/class/Group/group"
# label.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
get.group.label.column.index <- function(label.df){
  label.position <- match("group",  names(label.df))
  
  if (is.na(label.position)){
    label.position <- match("Group",  names(label.df))
  }
  
  if (is.na(label.position)){
    label.position <- match("Class",  names(label.df))
  }
  
  if (is.na(label.position)){
    label.position <- match("class",  names(label.df))
  }
  
  if (is.na(label.position)){
    print("Error: no group label column was found !")
  } else {
    #print(paste("Debug: group label was found in column:", label.position, "with name:", names(label.df)[label.position]))
    return(label.position)
  }
}

##Select the specific chi-square test according to the frequency in the table
# table: a data.frame contains the frequency table with two columns: "Var" and "Freq"
get.chi.square.TestMethod <- function(table){
  n <- sum(table$Freq)  # the total frequency: n
  if (n < 40){
    return("Fisher's exact test") # When n is less than 40, or E is less than 1, choose the result of Fisher's exact test;.
  } else {
    # the expected frequency within the cell is E
    if (sum(table$Freq>5)==length(table$Freq)){
      return("Pearson's chi-square") # When n is greater than or equal to 40 and E is greater than 5, look only at the Pearson card value.
    } else if (sum(table$Freq>1)==length(table$Freq)){
      return("Continuity correction") # When n is greater than or equal to 40 and E is less than 5 and greater than 1, choose the continuity correction value.
    } else {
      return("Fisher's exact test") # When E is less than 1, choose the result of Fisher's exact test;.
    }
  }
}

## compare categorical variables between groups
# cate.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# debug.activated: if yes, more calculation details will be printed
# detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
categorical.var.bet.group.diff.test <- function(cate.df, debug.activated, detect.chisq.test.inaccuracy){
  test.report <- data.frame()
  label.position <- get.group.label.column.index(cate.df)
  n.group <-length(levels(cate.df[, label.position]))
  
  if (missing(detect.chisq.test.inaccuracy)){
    # detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
    detect.chisq.test.inaccuracy <- T
  }
  
  # Set the threshold for the expected values (typically 5) in chisq.test
  # To automatically detect potential inaccuracies in the Chi-squared test and use Fisher's Exact Test when necessary
  threshold <- 5
  
  if (!is.na(label.position)){
    vars.to.test <- names(cate.df)[-label.position]
    for (var.n in 1:length(vars.to.test)) {
      var.name <- vars.to.test[var.n]
      var.table <- table(cate.df[[var.name]], cate.df[, label.position])
      TestMethod <- get.chi.square.TestMethod(as.data.frame(var.table))
      if (TestMethod == "Pearson's chi-square"){
        chisq_result <- chisq.test(var.table)

        # Check the expected values from the Chi-squared test
        expected_values <- chisq_result$expected
        
        # Determine if Fisher's Exact Test is needed
        if (detect.chisq.test.inaccuracy && any(expected_values < threshold)) {
          # Perform Fisher's Exact Test if any expected values are below the threshold
          fisher_result <- fisher.test(var.table, workspace = 2e8)
          print(paste("----  Potential inaccuracies was detected in ", chisq_result$method, "for", var.name,  "! Fisher's Exact Test was performed instead!"))
          
          # Check if odds ratio (OR) and confidence interval (CI) are present
          if (!is.null(fisher_result$estimate) && !is.null(fisher_result$conf.int)) {
            
            # If OR and CI are available, create a formatted string that includes them
            formatted_string <- sprintf("%s: %s, p=%.5f, odds ratio=%.4f, 95%% CI [%.5f, %.5f]",
                                        fisher_result$method,         # Fisher's Exact Test for Count Data
                                        fisher_result$alternative,     # Alternative hypothesis
                                        fisher_result$p.value,        # p-value
                                        fisher_result$estimate,       # odds ratio
                                        fisher_result$conf.int[1],    # lower bound of CI
                                        fisher_result$conf.int[2]    # upper bound of CI
            )
          } else {
            # If OR and CI are not available, create a formatted string without them
            formatted_string <- sprintf("%s: %s, p=%.5f",
                                        fisher_result$method,         # Fisher's Exact Test for Count Data
                                        fisher_result$alternative,       # alternative
                                        fisher_result$p.value        # p-value
            )
          }
          result <- fisher_result
        } else {
          # Use the Chi-squared test results if expected values are acceptable
          formatted_string <- sprintf("%s: X-squared=%.2f, df=%.0f, p=%.5f",
                                      chisq_result$method,          # Pearson's Chi-squared test
                                      chisq_result$statistic,       # X-squared value
                                      chisq_result$parameter,       # degrees of freedom
                                      chisq_result$p.value          # p-value
          )
          result <- chisq_result
        }
      } else if (TestMethod == "Continuity correction"){
        chisq_result <- chisq.test(var.table, correct = T)
        
        # Check the expected values from the Chi-squared test
        expected_values <- chisq_result$expected
        
        # Determine if Fisher's Exact Test is needed
        if (detect.chisq.test.inaccuracy && any(expected_values < threshold)) {
          # Perform Fisher's Exact Test if any expected values are below the threshold
          fisher_result <- fisher.test(var.table, workspace = 2e8)
          print(paste("----  Potential inaccuracies was detected in ", chisq_result$method, "for", var.name,  "! Fisher's Exact Test was performed instead!"))
          
          # Check if odds ratio (OR) and confidence interval (CI) are present
          if (!is.null(fisher_result$estimate) && !is.null(fisher_result$conf.int)) {
            
            # If OR and CI are available, create a formatted string that includes them
            formatted_string <- sprintf("%s: %s, p=%.5f, odds ratio=%.4f, 95%% CI [%.5f, %.5f]",
                                        fisher_result$method,         # Fisher's Exact Test for Count Data
                                        fisher_result$alternative,     # Alternative hypothesis
                                        fisher_result$p.value,        # p-value
                                        fisher_result$estimate,       # odds ratio
                                        fisher_result$conf.int[1],    # lower bound of CI
                                        fisher_result$conf.int[2]    # upper bound of CI
            )
          } else {
            # If OR and CI are not available, create a formatted string without them
            formatted_string <- sprintf("%s: %s, p=%.5f",
                                        fisher_result$method,         # Fisher's Exact Test for Count Data
                                        fisher_result$alternative,       # alternative
                                        fisher_result$p.value        # p-value
            )
          }
          result <- fisher_result
        } else {
          # Use the Chi-squared test results if expected values are acceptable
          formatted_string <- sprintf("%s: X-squared=%.2f, df=%.0f, p=%.5f",
                                      chisq_result$method,          # Pearson's Chi-squared test
                                      chisq_result$statistic,       # X-squared value
                                      chisq_result$parameter,       # degrees of freedom
                                      chisq_result$p.value          # p-value
          )
          result <- chisq_result
        }
      } else {
        #print(var.table)
        fisher_result <- fisher.test(var.table, workspace = 2e8)
        
        # Check if odds ratio (OR) and confidence interval (CI) are present
        if (!is.null(fisher_result$estimate) && !is.null(fisher_result$conf.int)) {
          
          # If OR and CI are available, create a formatted string that includes them
          formatted_string <- sprintf("%s: %s, p=%.5f, odds ratio=%.4f, 95%% CI [%.5f, %.5f]",
                                      fisher_result$method,         # Fisher's Exact Test for Count Data
                                      fisher_result$alternative,     # Alternative hypothesis
                                      fisher_result$p.value,        # p-value
                                      fisher_result$estimate,       # odds ratio
                                      fisher_result$conf.int[1],    # lower bound of CI
                                      fisher_result$conf.int[2]    # upper bound of CI
          )
        } else {
          # If OR and CI are not available, create a formatted string without them
          formatted_string <- sprintf("%s: %s, p=%.5f",
                                      fisher_result$method,         # Fisher's Exact Test for Count Data
                                      fisher_result$alternative,       # alternative
                                      fisher_result$p.value        # p-value
          )
        }
        result <- fisher_result
      }

      ## build a test report
      report <- data.frame(VariableName = var.name, VariableType="Categorical", NormalDistribution="NA", VariancesEquality="NA", TestMethod = formatted_string, P=result$p.value, 
                             Signif= convert.p.value.to.signif(result$p.value ))
      
      if (nrow(test.report)==0){
        test.report <- report
      } else {
        test.report <- rbind(test.report, report)  
      }
      
      ## logout test result if debug mode is activated.
      if (debug.activated){
        print(paste("--------", var.n, "--", var.name, "---------------"))
        print(report)
      }
    }
  }
  return(test.report)
}


## compare continuous variables WITH normal distributions between groups
# cont.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# debug.activated: if yes, more calculation details will be printed
# adjust.p: if yes, the obtained p-values of the pairwise comparisons are multiplied by the number of groups
normal.distributed.continuous.var.bet.group.diff.test <- function(cont.df, debug.activated){
  test.report <- data.frame()
  label.position <- get.group.label.column.index(cont.df)
  label.name <- names(cont.df)[label.position]
  
  if (!is.na(label.position)){
    vars.to.test <- names(cont.df)[-label.position]
    for (var.n in 1:length(vars.to.test)) {
      var.name <- vars.to.test[var.n]
      test.df <- subset(cont.df, select=c(var.name, label.name))
      names(test.df) <- c("Variable", "Class")
      
      ## 方差齐性检验
      # Test for Equality of Variances: Bartlett test, parametric tests, sensitive to the normality of the data, for multiple groups
      bar.test.result <- bartlett.test(Variable~Class, data = test.df)
      variance.equal <- bar.test.result$p.value>0.05 # no significant difference between the variances of the data
      
      if (length(unique(test.df$Class))==2){
        if (variance.equal){
          # independent, normally distributed, equal Variances, two groups -> t.test 
          result <- t.test(Variable~Class, var.equal=variance.equal, data=test.df)
          result.output.str <- sprintf("%s: t=%.2f, df=%.2f, p=%.3f, 95%% CI [%.2f, %.2f]",
                  result$method,
                  result$statistic, # t-value
                  result$parameter, # degrees of freedom
                  result$p.value,   # p-value
                  result$conf.int[1], # lower bound of CI
                  result$conf.int[2] # upper bound of CI
          )
          report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = result.output.str, P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value))
        } else {
          result <- wilcox.test(Variable~Class, data=test.df)
          result.output.str <- sprintf("%s: W=%.2f, p=%.3f",
                                       result$method,
                                       result$statistic,         # W-value (test statistic)
                                       result$p.value           # p-value
          )
          report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = result.output.str, P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value ))
        }
      } else {
        # independent, normally distributed, equal Variances, multiple groups -> one-way analysis of variance (ANOVA)
        if(variance.equal){
          result <- aov(Variable~Class, data=test.df)
          p <- summary(result)[[1]][["Pr(>F)"]][1]
          report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "One way anova", P=p,   Signif= convert.p.value.to.signif(p ))
        } else {
          result <- kruskal.test(Variable~Class, data=test.df)
          
          if (is.na(result$p.value)){
            print(paste("----------------", var.name, "---------------------"))
            print(result)
            report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=0.99,   Signif= convert.p.value.to.signif(1))
          } else {
            report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value ))
          }
        }
      }
      
      if (nrow(test.report)==0){
        test.report <- report
      } else {
        test.report <- rbind(test.report, report)  
      }
      
      ## logout test result if debug mode is activated.
      if (debug.activated){
        print(paste("--------", var.n, "--", var.name, "---------------"))
        print(result)
      }
    }
  }
  return(test.report)
}


# deprecated on 2024-09-25 
# ## compare continuous variables WITH normal distributions between groups
# # cont.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# # debug.activated: if yes, more calculation details will be printed
# # adjust.p: if yes, the obtained p-values of the pairwise comparisons are multiplied by the number of groups
# normal.distributed.continuous.var.bet.group.diff.test <- function(cont.df, debug.activated){
#   test.report <- data.frame()
#   label.position <- get.group.label.column.index(cont.df)
#   label.name <- names(cont.df)[label.position]
# 
#   if (!is.na(label.position)){
#     vars.to.test <- names(cont.df)[-label.position]
#     for (var.n in 1:length(vars.to.test)) {
#       var.name <- vars.to.test[var.n]
#       test.df <- subset(cont.df, select=c(var.name, label.name))
#       names(test.df) <- c("Variable", "Class")
#       
#       ## 方差齐性检验
#       # Test for Equality of Variances: Bartlett test, parametric tests, sensitive to the normality of the data, for multiple groups
#       bar.test.result <- bartlett.test(Variable~Class, data = test.df)
#       variance.equal <- bar.test.result$p.value>0.05 # no significant difference between the variances of the data
#       
#       if (length(unique(test.df$Class))==2){
#         if (variance.equal){
#           # independent, normally distributed, equal Variances, two groups -> t.test 
#           result <- t.test(Variable~Class, var.equal=variance.equal, data=test.df)
#           report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "T test", P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value ))
#         } else {
#           result <- wilcox.test(Variable~Class, data=test.df)
#           report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "Mann-Whitney-Wilcoxin test", P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value ))
#         }
#       } else {
#         # independent, normally distributed, equal Variances, multiple groups -> one-way analysis of variance (ANOVA)
#         if(variance.equal){
#           result <- aov(Variable~Class, data=test.df)
#           p <- summary(result)[[1]][["Pr(>F)"]][1]
#           report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "One way anova", P=p,   Signif= convert.p.value.to.signif(p ))
#         } else {
#           result <- kruskal.test(Variable~Class, data=test.df)
# 
#           if (is.na(result$p.value)){
#             print(paste("----------------", var.name, "---------------------"))
#             print(result)
#             report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=1,   Signif= convert.p.value.to.signif(1))
#           } else {
#             report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="TRUE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=result$p.value,   Signif= convert.p.value.to.signif(result$p.value ))
#           }
#         }
#       }
#       
#       if (nrow(test.report)==0){
#         test.report <- report
#       } else {
#         test.report <- rbind(test.report, report)  
#       }
#       
#       ## logout test result if debug mode is activated.
#       if (debug.activated){
#         print(paste("--------", var.n, "--", var.name, "---------------"))
#         print(result)
#       }
#     }
#   }
#   return(test.report)
# }


## compare continuous variables WITHOUT normal distributions between groups
# cont.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# debug.activated: if yes, more calculation details will be printed
# adjust.p: if yes, the obtained p-values of the pairwise comparisons are multiplied by the number of groups
not.normal.distributed.continuous.var.bet.group.diff.test <- function(cont.df, debug.activated){
  test.report <- data.frame()
  label.position <- get.group.label.column.index(cont.df)
  label.name <- names(cont.df)[label.position]

  if (!is.na(label.position)){
    vars.to.test <- names(cont.df)[-label.position]
    for (var.n in 1:length(vars.to.test)) {
      var.name <- vars.to.test[var.n]
      test.df <- subset(cont.df, select=c(var.name, label.name))
      names(test.df) <- c("Variable", "Class")
      
      ## logout test result if debug mode is activated.
      if (debug.activated){
        print(paste("--------", var.n, "--", var.name, "---------------"))
      }
      
      ## 方差齐性检验
      # Test for Equality of Variances: Levene test Non-parametric tests, broader range of application
      library(car)
      #print(typeof(test.df$Variable))
      lev.test.result <- leveneTest(Variable~Class, data = test.df)
      variance.equal <- lev.test.result$`Pr(>F)`[1]>0.05 # no significant difference between the variances of the data
      
      independent <- TRUE
      if (length(unique(test.df$Class))==2){
        if (independent){
          ## Two independent samples, use Mann-Whitney-Wilcoxin test like: wilcox.test(continuous variable name, group variable name, data=data frame name) [paired=FALSE by default]
          result <- wilcox.test(Variable~Class, data=test.df)
          result.output.str <- sprintf("%s: W=%.2f, p=%.3f",
                                       result$method,
                                       result$statistic,         # W-value (test statistic)
                                       result$p.value           # p-value
          )
          if (is.na(result$p.value)){
            report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = result.output.str, P=0.99, Signif= convert.p.value.to.signif(1))
            print(paste("Error: P value is NA by test the variable:", var.name))
          } else {
            report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = result.output.str, P=result$p.value, Signif= convert.p.value.to.signif(result$p.value))
          }
        } else {
          ## Two paired samples, use Wilcoxin signed rank sum test like: wilcox.test(variable 1,variable 2,paired=TRUE)
          #result <- wilcox.test(var1, var2, data=test.df, paired=TRUE)
        }
      } else {
        ## Multiple independent samples, use Kruskal-Wallis test like: kruskal.test(continuous variable name, group variable name, data=data frame name)
        result <- kruskal.test(Variable~Class, data=test.df)
        report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=result$p.value,    Signif= convert.p.value.to.signif(result$p.value ))
      }
      
      if (nrow(test.report)==0){
        test.report <- report
      } else {
        test.report <- rbind(test.report, report)  
      }
      
      ## logout test result if debug mode is activated.
      if (debug.activated){
        print(report)
      }
    }
  }
  return(test.report)
}


# deprecated on 2024-09-25 
# ## compare continuous variables WITHOUT normal distributions between groups
# # cont.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# # debug.activated: if yes, more calculation details will be printed
# # adjust.p: if yes, the obtained p-values of the pairwise comparisons are multiplied by the number of groups
# not.normal.distributed.continuous.var.bet.group.diff.test <- function(cont.df, debug.activated){
#   test.report <- data.frame()
#   label.position <- get.group.label.column.index(cont.df)
#   label.name <- names(cont.df)[label.position]
#   
#   if (!is.na(label.position)){
#     vars.to.test <- names(cont.df)[-label.position]
#     for (var.n in 1:length(vars.to.test)) {
#       var.name <- vars.to.test[var.n]
#       test.df <- subset(cont.df, select=c(var.name, label.name))
#       names(test.df) <- c("Variable", "Class")
#       
#       ## logout test result if debug mode is activated.
#       if (debug.activated){
#         print(paste("--------", var.n, "--", var.name, "---------------"))
#       }
#       
#       ## 方差齐性检验
#       # Test for Equality of Variances: Levene test Non-parametric tests, broader range of application
#       library(car)
#       #print(typeof(test.df$Variable))
#       lev.test.result <- leveneTest(Variable~Class, data = test.df)
#       variance.equal <- lev.test.result$`Pr(>F)`[1]>0.05 # no significant difference between the variances of the data
#       
#       independent <- TRUE
#       if (length(unique(test.df$Class))==2){
#         if (independent){
#           ## Two independent samples, use Mann-Whitney-Wilcoxin test like: wilcox.test(continuous variable name, group variable name, data=data frame name) [paired=FALSE by default]
#           result <- wilcox.test(Variable~Class, data=test.df)
#           if (is.na(result$p.value)){
#             report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = "Mann-Whitney-Wilcoxin test", P=1, Signif= convert.p.value.to.signif(1))
#             print(paste("Error: P value is NA by test the variable:", var.name))
#           } else {
#             report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = "Mann-Whitney-Wilcoxin test", P=result$p.value, Signif= convert.p.value.to.signif(result$p.value))
#           }
#         } else {
#           ## Two paired samples, use Wilcoxin signed rank sum test like: wilcox.test(variable 1,variable 2,paired=TRUE)
#           #result <- wilcox.test(var1, var2, data=test.df, paired=TRUE)
#         }
#       } else {
#         ## Multiple independent samples, use Kruskal-Wallis test like: kruskal.test(continuous variable name, group variable name, data=data frame name)
#         result <- kruskal.test(Variable~Class, data=test.df)
#         report <- data.frame(VariableName = var.name, VariableType="Continuous", NormalDistribution="FALSE", VariancesEquality=variance.equal, TestMethod = "Kruskal-Wallis test", P=result$p.value,    Signif= convert.p.value.to.signif(result$p.value ))
#       }
#       
#       if (nrow(test.report)==0){
#         test.report <- report
#       } else {
#         test.report <- rbind(test.report, report)  
#       }
#       
#       ## logout test result if debug mode is activated.
#       if (debug.activated){
#         print(result)
#       }
#     }
#   }
#   return(test.report)
# }



## compare variables between groups
# input.df: a data.frame contains variables and a group label column with name: Class, class, group, or Group
# debug.activated: if yes, more calculation details will be printed
# return.signif.vars: if yes, only significant variables will be returned
# detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
between.groups.difference.test <- function(input.df, debug.activated, return.signif.vars, detect.chisq.test.inaccuracy){
  if (missing(detect.chisq.test.inaccuracy)){
    # detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
    detect.chisq.test.inaccuracy <- T
  }
  
  label.position <- get.group.label.column.index(input.df)
  label.name <- names(input.df)[label.position]
  vars.to.test <- names(input.df)[-label.position]
  cat.vars <- c() # categorical variables
  nor.dis.con.vars <- c() # continuous variables with normal distributions
  non.nor.dis.con.vars <- c() # continuous variables without normal distributions
  max.allowed.groups.count <- 8
  for(var in vars.to.test){
    type.df <- subset(input.df, select=c(var, label.name))
    names(type.df) <- c("Variable", "Class")
    if (debug.activated){
      print(paste("-------", var, "------------------------------------------------"))
    }
    if(sum(is.na(type.df$Variable))>0){
      print(paste("Ignore", sum(is.na(type.df$Variable)), "NA values by testing the variable:", var))
      type.df <- na.omit(type.df)
    }
    
    
    identical.values.in.group <- FALSE
    for (group.label in levels(type.df$Class)) {
      group.df <- subset(type.df, Class==group.label)
      if(length(unique(group.df$Variable))==1){
        identical.values.in.group <- TRUE
        break()
      }
    }
    
    if(identical.values.in.group){
      if (is.factor(type.df$Variable)|is.character(type.df$Variable)){
        cat.vars <- c(cat.vars, var)
        if (debug.activated){
          print(paste("Warning: use chi square method directly for the variable", var, "because it only has identical value", group.df$Variable[1], "in the group", group.label))
        }
      } else if(is.numeric(type.df$Variable)){
        non.nor.dis.con.vars <- c(non.nor.dis.con.vars, var)
        if (debug.activated){
          print(paste("Warning: use non-parametic method directly for the variable", var, "because it only has identical value", group.df$Variable[1], "in the group", group.label))
        }
      } else {
        print(paste("Error: unsupport type of variable for intergroup difference test", typeof(type.df$Variable)))
      }
    } else {
      
      if (is.factor(type.df$Variable)|is.character(type.df$Variable)){
        cat.vars <- c(cat.vars, var)
      } else if(is.numeric(type.df$Variable)) {
        ## Shapiro-Wilk test, when and only when both p-values are greater than 0.05, indicates that the data are normally distributed
        normal.distributed <- T
        for (group.n in levels(type.df$Class)) {
          sha.test <- shapiro.test(type.df[type.df$Class==group.n, "Variable"])
          #print(sha.test$p.value)
          if (sha.test$p.value<=0.05){
            normal.distributed <- F
            break()
          }
        }
        
        if (normal.distributed){
          nor.dis.con.vars <- c(nor.dis.con.vars, var)
        } else {
          non.nor.dis.con.vars <- c(non.nor.dis.con.vars, var)
        }
        
      } else {
        print(paste("Error: unsupport type of variable for intergroup difference test", typeof(type.df$Variable)))
      }
    }
  }
  
  if (debug.activated){
    print(paste("-------", length(cat.vars), "of", length(vars.to.test), "variables are categorical variables: -------------"))
    print(cat.vars)
    print(paste("-------", length(nor.dis.con.vars), "of", length(vars.to.test), "variables are continuous variables with normal distributions: -------------"))
    print(nor.dis.con.vars)
    print(paste("-------", length(non.nor.dis.con.vars), "of", length(vars.to.test), "variables are continuous variables without normal distributions: -------------"))
    print(non.nor.dis.con.vars)
  }
  
  final.report <- data.frame()
  if (length(cat.vars)>0){
    chis.quare.test.df <- subset(input.df, select=c(cat.vars, label.name))
    chis.quare.test.df.test.reports <- categorical.var.bet.group.diff.test(chis.quare.test.df, debug.activated, detect.chisq.test.inaccuracy)
    final.report <- chis.quare.test.df.test.reports
  }
  
  if (length(nor.dis.con.vars)>0){
    cont.normal.dis.df <- subset(input.df, select=c(nor.dis.con.vars, label.name))
    cont.normal.dis.df.test.reports <- normal.distributed.continuous.var.bet.group.diff.test(cont.normal.dis.df, debug.activated)
    
    if (nrow(final.report)==0){
      final.report <- cont.normal.dis.df.test.reports
    } else {
      final.report <- rbind(final.report, cont.normal.dis.df.test.reports)
    }
  }
  
  if (length(non.nor.dis.con.vars)>0){
    cont.not.normal.dis.df <- subset(input.df, select=c(non.nor.dis.con.vars, label.name))
    cont.not.normal.dis.df.test.reports <- not.normal.distributed.continuous.var.bet.group.diff.test(cont.not.normal.dis.df, debug.activated)
    
    if (nrow(final.report)==0){
      final.report <- cont.not.normal.dis.df.test.reports
    } else {
      final.report <- rbind(final.report, cont.not.normal.dis.df.test.reports)
    }
  }
  
  final.report$PValue <- final.report$P
  for (n.row in 1:nrow(final.report)) {
    if (is.na(final.report$P[n.row]) || final.report$P[n.row]=="" || final.report$P[n.row]=="NA"){
      print("Skip format this p value")
    } else {
      formatted.p <- final.report$P[n.row]
      if (!is.numeric(final.report$P[n.row])){
        formatted.p <- as.numeric(final.report$P[n.row])
      }
      if (formatted.p>0.99){
        formatted.p <- 0.99
      } else if (formatted.p>0.01){
        formatted.p <- specify_decimal(formatted.p, 2)
      } else if (formatted.p>0.001){
        formatted.p <- specify_decimal(formatted.p, 3)
      } else if (formatted.p>0.0001){
        formatted.p <- specify_decimal(formatted.p, 4)
      } else {
        formatted.p <- "<.0001"
      }
      final.report$PValue[n.row] <- formatted.p
    }
  }
  #final.report$PValue <- sapply(final.report$P, specify_decimal, 5)
  final.report$PValue[n.row] <- as.character( final.report$PValue[n.row])
  formated.final.report <- subset(final.report, select=c("VariableName", "PValue", "Signif", "P", names(final.report)[2:5]))
  
  if(return.signif.vars){
    return(subset(formated.final.report, Signif!="ns"))
  } else{
    return(formated.final.report)
  }
}

## combined function of build report and between.groups.difference.test 
## that summarize the n(%), mean(SD), or median (IQR) and pairwise and overall group difference of a dataframe and provide a report
# target.df: a data.frame contains variables and a group label column
# group.label.name: a name of the group label column
# skip.column.names: names of columns that needs to be excluded for summary
# debug.activated: if yes, more calculation details will be printed
# detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
build.df.summary <- function(target.df, group.label.name, skip.column.names, effective.digits, debug.activated, pair.wise.test.enabled, only.mean.sd, group.test.enabled, detect.chisq.test.inaccuracy){
  Only.Summary <- F
  if (missing(group.label.name)){
    print("Warning: no group factor was provided, only a summary of the input data frame will be generated!")
    Only.Summary <- T
  }
  
  df.IDs <- target.df[, 1]
  
  if (missing(pair.wise.test.enabled)){
    pair.wise.test.enabled <- TRUE
    print("Pair-wise difference tests are enabled by default!")
  }
  
  if (missing(only.mean.sd)){
    only.mean.sd <- TRUE
    print("Only mean and standard deviation of continuous variables are computed by default!")
  }
  
  if (missing(group.test.enabled)){
    group.test.enabled <- T
  }
  
  if (missing(detect.chisq.test.inaccuracy)){
    # detect.chisq.test.inaccuracy: if TRUE, fischer exact test will be performed when potential inaccuracy was detected by chisq.test
    detect.chisq.test.inaccuracy <- T
  }
  
  if (!is.factor(target.df[, group.label.name])&&!Only.Summary){
    print("Warning: the group variable is not a factor, it will be converted automatically!")
  }
  
  print("1. ---------- Skip the following columns by generating data frame summary: --------")
  print(skip.column.names)
  if (length(skip.column.names)>0){
    target.df <- target.df[ , -which(names(target.df) %in% skip.column.names)]
  }
  
  if(Only.Summary){
    vars.to.summary <- names(target.df)
    df.report <- data.frame(Group=c("n"), All=nrow(target.df), Format=c(""))
    
    for(index in 1:length(vars.to.summary)){
      var.name <- vars.to.summary[index]
      #print(paste("2. ---------- summarize variable:", var.name, "--------"))
      target.var <- target.df[[var.name]]
      
      ## check NA values and exclude NA
      count.NAs <- sum(is.na(target.var))
      NA.row.IDs <- paste(df.IDs[is.na(target.df[[var.name]])], collapse = ", ") 
      target.var <- target.var[!is.na(target.var)]
      
      if (is.factor(target.var)||is.character(target.var)){
        print(paste("3. ---------- calculate n(%) of the categorical variable:", var.name, "--------")) 
        var.df.per.group <- as.data.frame(table(target.var))
        var.df.per.group$Format <- rep("", nrow(var.df.per.group))
        names(var.df.per.group) <- names(df.report)
        
        overall.count <- sum(var.df.per.group$All)
        for (n.type in var.df.per.group$Group) {
          count.per.type <- as.numeric(var.df.per.group[var.df.per.group$Group==n.type,  "All"])
          var.df.per.group[var.df.per.group$Group==n.type,  "All"] <- paste(count.per.type, " (", specify_decimal(count.per.type/overall.count*100, effective.digits), "%)", sep="")
        }
        
        df.report <- rbind(df.report, c(var.name, rep("", ncol(df.report)-2), "n(%)"))
        df.report <- rbind(df.report, var.df.per.group)
      } else if (is.numeric(target.var)&& length(unique(target.var))!=1){
        ## Shapiro-Wilk test, when and only when both p-values are greater than 0.05, indicates that the data are normally distributed
        sha.test <- shapiro.test(target.var)
        #print(sha.test$p.value)
        normal.distributed <- sha.test$p.value>0.05
        
        numeric.var.output <- c()
        if (normal.distributed){
          print(paste("3. ---------- calculate the continuous variables WITH normal distributions:", var.name, "--------"))
          # use mean (sd) for variables with normal distribution
          numeric.var.output <- c(numeric.var.output, paste(specify_decimal(mean(target.var), effective.digits), " (", specify_decimal(sd(target.var), effective.digits), ")", sep = ""))
          calculation <- "mean(SD)"
        } else {
          print(paste("3. ---------- calculate the continuous variables WITHOUT normal distributions:", var.name, "--------"))
          if (only.mean.sd){
            # use mean (sd) for variables with normal distribution
            numeric.var.output <- c(numeric.var.output, paste(specify_decimal(mean(target.var), effective.digits), " (", specify_decimal(sd(target.var), effective.digits), ")", sep = ""))
            calculation <- "mean(SD)"
          } else {
            # Calculate Q1 and Q3
            quantiles <- quantile(target.var, probs = c(0.25, 0.75))
            # Print Q1 and Q3
            Q1 <- specify_decimal(quantiles[1], effective.digits)
            Q3 <- specify_decimal(quantiles[2], effective.digits)
            
            # use median (IQR range) for variables without normal distribution
            numeric.var.output <- c(numeric.var.output, paste(specify_decimal(median(target.var), effective.digits), " (", specify_decimal(IQR(target.var), effective.digits), " Q1-Q3: ", Q1, "-", Q3, ")", sep = ""))
            calculation <- "median(IQR)"     
          }
        }
        df.report <- rbind(df.report, c(var.name, numeric.var.output, calculation))
      }
      
      if (count.NAs>0){
        df.report <- rbind(df.report, c("NAs", paste("n=", count.NAs, " ID: ", NA.row.IDs, sep = ""), ""))
      }
      if (debug.activated){
        print(df.report)
      }
    }
    return(df.report)
  } else {
    vars.to.summary <- setdiff(names(target.df), group.label.name)
    group.column <- grep(group.label.name, colnames(target.df))
    
    df.report <- as.data.frame(table(target.df[, group.column]))
    if (debug.activated){
      print("---------------------------------------------- ----------------- ---------------------------------------")
      print(df.report)
    }
    df.report <- reshape2::dcast(df.report, . ~ Var1, value.var = "Freq")
    names(df.report)[1] <- group.label.name
    df.report[[group.label.name]][1] <- paste("n=", nrow(target.df), sep = "")
    df.report$Format <- c("")
    #print(df.report)
    
    for(index in 1:length(vars.to.summary)){
      var.name <- vars.to.summary[index]
      #print(paste("2. ---------- summarize variable:", var.name, "--------"))
      var.df <- subset(target.df, select=c(var.name, group.label.name))
      names(var.df) <- c("Variable", "Group")
      count.NAs <- sum(is.na(var.df$Variable))
      
      if (is.factor(var.df$Variable)||is.character(var.df$Variable)){
        print(paste("3. ---------- calculate n(%) of the categorical variable:", var.name, "--------"))
        var.df.per.group <- as.data.frame(table(var.df$Variable, var.df$Group))
        var.df.per.group.df <- reshape2::dcast(var.df.per.group, Var1 ~ Var2, value.var = "Freq")
        NAs.per.var <- c()
        for (group.n in levels(var.df$Group)) {
          var.values.per.group <- var.df[var.df$Group==group.n, "Variable"]
          count.NAs <- sum(is.na(var.values.per.group))
          var.values.per.group <- var.values.per.group[!is.na(var.values.per.group)]
          NAs.per.var <- c(NAs.per.var, count.NAs)
          n.probands.per.group <- length(var.values.per.group)
          var.df.per.group.df[[group.n]] <- paste(var.df.per.group.df[[group.n]], " (", specify_decimal(var.df.per.group.df[[group.n]]/n.probands.per.group*100, effective.digits), "%)", sep="")
        }
        names(var.df.per.group.df)[1] <- group.label.name
        var.df.per.group.df$Format <- rep("", nrow(var.df.per.group.df))
        #print(var.df.per.group.df)
        
        df.report <- rbind(df.report, c(var.name, rep("", ncol(df.report)-2), "n(%)"))
        df.report <- rbind(df.report, var.df.per.group.df)
        if (sum(NAs.per.var)>0){
          NAs.per.var[NAs.per.var==0] <- ""
          df.report <- rbind(df.report, c("NAs", NAs.per.var, ""))
        }
        #print(var.df.per.group.df)
      } else if (is.numeric(var.df$Variable)&& length(unique(var.df$Variable))!=1){
        ## Shapiro-Wilk test, when and only when both p-values are greater than 0.05, indicates that the data are normally distributed
        normal.distributed <- T
        for (group.n in levels(var.df$Group)) {
          variable.per.group <- var.df[var.df$Group==group.n, "Variable"]
          if (length(unique(variable.per.group)) == 1){
            normal.distributed <- F
            break()
          } else {
            sha.test <- shapiro.test(variable.per.group)
            #print(sha.test$p.value)
            if (sha.test$p.value<=0.05){
              normal.distributed <- F
              break()
            }
          }
        }
        
        if (normal.distributed){
          print(paste("3. ---------- calculate the continuous variables WITH normal distributions:", var.name, "--------"))
        } else {
          print(paste("3. ---------- calculate the continuous variables WITHOUT normal distributions:", var.name, "--------"))
        }
        
        numeric.var.output <- c()
        NAs.per.var <- c()
        
        if (!is.factor(var.df$Group)){
          print("Error: please convert the group label to a factor variable at first!")
        }
        
        for (group.n in levels(var.df$Group)) {
          var.values.per.group <- var.df[var.df$Group==group.n, "Variable"]
          count.NAs <- sum(is.na(var.values.per.group))
          var.values.per.group <- var.values.per.group[!is.na(var.values.per.group)]
          NAs.per.var <- c(NAs.per.var, count.NAs)
          if (normal.distributed){
            # use mean (sd) for variables with normal distribution
            numeric.var.output <- c(numeric.var.output, paste(specify_decimal(mean(var.values.per.group), effective.digits), " (", specify_decimal(sd(var.values.per.group), effective.digits), ")", sep = ""))
            calculation <- "mean(SD)"
          } else {
            if (only.mean.sd){
              # use mean (sd) for variables with normal distribution
              numeric.var.output <- c(numeric.var.output, paste(specify_decimal(mean(var.values.per.group), effective.digits), " (", specify_decimal(sd(var.values.per.group), effective.digits), ")", sep = ""))
              calculation <- "mean(SD)"
            } else {
              # Calculate Q1 and Q3
              quantiles <- quantile(var.values.per.group, probs = c(0.25, 0.75))
              # Print Q1 and Q3
              Q1 <- specify_decimal(quantiles[1], effective.digits)
              Q3 <- specify_decimal(quantiles[2], effective.digits)
              
              # use median (IQR range) for variables without normal distribution
              numeric.var.output <- c(numeric.var.output, paste(specify_decimal(median(var.values.per.group), effective.digits), " (", specify_decimal(IQR(var.values.per.group), effective.digits), " Q1-Q3: ", Q1, "-", Q3, ")", sep = ""))
              
              # # use median (IQR range) for variables without normal distribution
              # numeric.var.output <- c(numeric.var.output, paste(specify_decimal(median(var.values.per.group), effective.digits), " (", specify_decimal(IQR(var.values.per.group), effective.digits), ")", sep = ""))
              calculation <- "median(IQR)"     
            }
          }
        }
        
        df.report <- rbind(df.report, c(var.name, numeric.var.output, calculation))
        if (sum(NAs.per.var)>0){
          NAs.per.var[NAs.per.var==0] <- ""
          df.report <- rbind(df.report, c("NAs", NAs.per.var, ""))
        }
      }
    }
    
    if (length(levels(target.df[, group.column]))==1){
      print("Error: the group factor has only one level, return the summary table only!")
      return(df.report)
    }
    
    if (group.test.enabled){
      print(paste("4. ---------- test variable between", group.label.name, "--------"))
      names(target.df)[group.column] <- "Group"
      target.df.test <- between.groups.difference.test(target.df, debug.activated, F, detect.chisq.test.inaccuracy)
      group.diff.test <- target.df.test[, c(1, 4, 2, 3)]
      test.col.names <- c(group.label.name, "P", "P-Format", "All")
      #print(target.df.test)
      
      group.levels <- levels(target.df$Group)
      test.combinations <- combn(group.levels, 2, simplify = FALSE)
      
      for(n.comb in 1:length(test.combinations)){
        print(paste("5. ---------- test variable between", test.combinations[[n.comb]], "--------"))
        sub.target.df <- subset(target.df, Group%in%test.combinations[[n.comb]])
        sub.target.df$Group <- factor(sub.target.df$Group)
        
        sub.target.df.test <- between.groups.difference.test(sub.target.df, debug.activated, F, detect.chisq.test.inaccuracy)
        names(sub.target.df.test)[-1] <- paste(names(sub.target.df.test)[-1], n.comb, sep = "")
        print(sub.target.df.test)
        group.diff.test <-plyr::join(group.diff.test, sub.target.df.test[, c(1, 2, 3)], by="VariableName")
        test.col.names <- c(test.col.names, paste(test.combinations[[n.comb]][1], "-", test.combinations[[n.comb]][2], ".P", sep = ""), paste(test.combinations[[n.comb]][1], test.combinations[[n.comb]][2], sep = "-"))
      }
      names(group.diff.test) <-test.col.names
      group.diff.test <- cbind(group.diff.test, target.df.test[, c(5, 8, 6, 7)])
      names(group.diff.test)[1] <- group.label.name
      final.report <- plyr::join(df.report, group.diff.test, by=group.label.name)
      
      #final.report[final.report$All=="****", "Overall.P"] <- "<.0001"
    } else {
      final.report <- df.report
    }
    final.report[is.na(final.report)] <-""
    return(final.report)
  }
}


## combined function of visualizing feature distributiont 
# target.df: a data.frame contains variables and a group label column
# group.label.name: a name of the group label column
# skip.column.names: names of columns that needs to be excluded for summary
# m.font.size: font size in the figure
# n.plots.per.fig: number of subplots in the figure
# n.plots.per.row: number of subplots in a row
# fig.title: title of the figure
# figure.output.folder: path to save the figure
show.features.distribution <- function(target.df, group.label.name, skip.column.names, m.font.size, n.plots.per.fig, n.plots.per.row, fig.title, figure.output.folder){
  if (!dir.exists(figure.output.folder)){
    dir.create(figure.output.folder, showWarnings = T)
  }
  
  feature.names <- setdiff(names(target.df), group.label.name)
  feature.names <- setdiff(feature.names, skip.column.names)
  #feature.names <- feature.names[1:6]
  
  #m.font.size <- 14
  m.theme1 <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                    plot.title = element_text(size = m.font.size*1.2, face="bold"),
                    axis.text.y = element_blank(),
                    axis.title.y = element_blank(),
                    axis.text.x =element_text(size = m.font.size, color = "black"),
                    axis.title.x = element_blank(),
                    legend.text = element_text(size = m.font.size, color = "black"),
                    panel.grid.major.x = element_line(colour = "#e1e1e1"), # add horizontal grid
                    panel.grid.major.y = element_line(colour = "#e1e1e1"), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_rect(fill = "white"), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "none")
  
  m.theme2 <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                    plot.title = element_text(size = m.font.size*1.2, face="bold"),
                    axis.text.y = element_text(size = m.font.size, color = "black"),
                    axis.title.y = element_text(size = m.font.size, face="bold"),
                    axis.text.x =element_text(size = m.font.size, color = "black"),
                    axis.title.x = element_blank(),
                    legend.text = element_text(size = m.font.size, color = "black"),
                    panel.grid.major.x = element_line(colour = "#e1e1e1"), # add horizontal grid
                    panel.grid.major.y = element_line(colour = "#e1e1e1"), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_rect(fill = "white"), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "none")
  
  m.theme3 <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                    plot.title = element_text(size = m.font.size*1.2, face="bold"),
                    axis.text.y = element_blank(),
                    axis.title.y = element_blank(),
                    axis.text.x =element_text(size = m.font.size, color = "black"),
                    axis.title.x = element_blank(),
                    legend.text = element_text(size = m.font.size, color = "black"),
                    panel.grid.major.x = element_line(colour = "#e1e1e1"), # add horizontal grid
                    panel.grid.major.y = element_line(colour = "#e1e1e1"), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_rect(fill = "white"), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "top")
  
  start.indexes <- seq(1, length(feature.names), n.plots.per.fig)
  for (var.start.index in 1: length(start.indexes)) {
    if (var.start.index<length(start.indexes)){
      print(paste("Ploting variables", start.indexes[var.start.index], "-", (start.indexes[var.start.index+1]-1), fig.title))
      feature.names.per.plot <- feature.names[start.indexes[var.start.index]: (start.indexes[var.start.index+1]-1)]
      feature.indexes <- paste(start.indexes[var.start.index], (start.indexes[var.start.index+1]-1), sep = "-")
    } else {
      print(paste("Ploting variables", start.indexes[var.start.index], "-", length(feature.names), fig.title))
      feature.names.per.plot <- feature.names[start.indexes[var.start.index]: length(feature.names)]
      feature.indexes <- paste(start.indexes[var.start.index], length(feature.names), sep = "-")
    }
    
    if (length(feature.names.per.plot)>0){
      m.fig.list <- vector(mode = "list", length = n.plots.per.fig)
      m.fig.list2 <- vector(mode = "list", length = n.plots.per.fig)
      fig.count <-1
      for (n.feature.per.plot in feature.names.per.plot) {
        per.feature.df <- subset(target.df, select=c(group.label.name, n.feature.per.plot))
        names(per.feature.df) <- c("Group", "Variable")
        if (is.character(per.feature.df$Variable)){
          per.feature.df$Variable <- as.numeric(factor(per.feature.df$Variable))
        } else if  (is.factor(per.feature.df$Variable)){
          per.feature.df$Variable <- as.numeric(per.feature.df$Variable)
        }
        
        max.var <- max(per.feature.df$Variable)
        min.var <- min(per.feature.df$Variable)
        range.var <- max(per.feature.df$Variable)-min(per.feature.df$Variable)
        signif.text.y.pos <- min.var
        
        signif.levels <- compare_means(Variable~Group, data = per.feature.df, method = "kruskal.test")
        signif.levels.2 <- compare_means(Variable~Group, data = per.feature.df)
        signif.levels.text <- c(signif.levels$p.signif, signif.levels.2$p.signif)
        
        fig.f <- ggplot(data = per.feature.df)+
          ggdist::stat_halfeye(aes(x=Group, y=Variable, fill=Group), adjust = .5, width = .3, .width = 0, justification = -.3, point_colour = NA, alpha=0.7) +
          geom_boxplot(aes(x=Group, y=Variable, color=Group), width = .1, outlier.color = "black") +
          gghalves::geom_half_point(aes(x=Group, y=Variable, color=Group), side = "l", transformation = position_jitter(width = 0.08, height = 0.02, seed=1), alpha=0.4)+
          stat_summary(aes(x=Group, y=Variable, color=Group), fun = "mean", geom = "point", size=1.2)+
          #stat_compare_means(aes(x=Group, y=Variable, color=Group, label = paste0("p = ", ..p.format..)), method = "kruskal.test", label.y = signif.text.y.pos, size=m.font.size/.pt)+
          annotate(geom="text", x=1.5, y=signif.text.y.pos, label=paste(signif.levels.text,collapse=" "), color="black", size=m.font.size/.pt*1.5, hjust = 0)+
          labs(title = paste(start.indexes[var.start.index]+fig.count-1, n.feature.per.plot))+
          scale_y_continuous(limits = c(min.var-0.03*range.var, max.var+0.03*range.var))+
          coord_flip()
        if (n.feature.per.plot==feature.names.per.plot[1]){
          m.fig.list[[fig.count]] <- fig.f + m.theme2
        } else {
          m.fig.list[[fig.count]] <- fig.f + m.theme1
        }
        
        signif.text.y.pos <- max.var
        fig.f2 <- ggplot(data = per.feature.df)+
          geom_density(aes(y=Variable, color=Group, x=..scaled..))+
          geom_boxplot(aes(x=-0.2, y=Variable, fill=Group), position = position_dodge(width = 0.2), width = .18, outlier.color = "black")+
          stat_summary(aes(x=-0.2, y=Variable, fill=Group), position = position_dodge(width = 0.2), fun = "mean", geom = "point", size=1.2)+
          annotate(geom="text", x=0.8, y=signif.text.y.pos, label=paste(signif.levels.text,collapse=" "), color="black", size=m.font.size/.pt*1.5, hjust = 1)+
          #geom_density(aes(x=1, y=Variable, color=Group, labels=..scaled..))+
          #ggdist::stat_halfeye(aes(x=1, y=Variable, fill=Group), adjust = .5, width = .3, .width = 0, justification = -.3, point_colour = NA, alpha=0.3) +
          #geom_boxplot(aes(x=1, y=Variable, color=Group), position = position_dodge(width = 0.1), width = .08, outlier.shape = NA)+
          #stat_summary(aes(x=1, y=Variable, color=Group), position = position_dodge(width = 0.1), fun = "mean", geom = "point", size=1.2)+
          #stat_compare_means(aes(x=1, y=Variable, color=Group, label = paste0("p = ", ..p.format..)), method = "kruskal.test", label.y = signif.text.y.pos, size=m.font.size/.pt)+
          labs(title = paste(start.indexes[var.start.index]+fig.count-1, n.feature.per.plot))+
          scale_y_continuous(limits = c(min.var-0.03*range.var, max.var+0.03*range.var))+
          coord_flip()
        if (n.feature.per.plot==feature.names.per.plot[1]){
          m.fig.list2[[fig.count]] <- fig.f2 + m.theme3
        } else {
          m.fig.list2[[fig.count]] <- fig.f2 + m.theme1
        }
        
        fig.count <- fig.count + 1
      }
      
      # for (fig.index in 1:length(m.fig.list)) {
      #   if (is.null(m.fig.list[[fig.index]])){
      #     m.fig.list[[fig.index]] <- ggplot()
      #   }
      # }
      
      for (fig.index in 1:length(m.fig.list2)) {
        if (is.null(m.fig.list2[[fig.index]])){
          m.fig.list2[[fig.index]] <- ggplot()
        }
      }
      
      full.figure <- ggarrange(plots = m.fig.list, ncol = n.plots.per.row, top = text_grob(paste(fig.title, feature.indexes), face = "bold", size = m.font.size*1.2))
      save.fig(fig = full.figure, save.path = figure.output.folder, save.name = paste(fig.title, "(", feature.indexes, ").jpeg", sep = ""), save.width = 60, save.height = 40, save.dpi = 400)
      full.figure2 <- ggarrange(plots = m.fig.list2, ncol = n.plots.per.row, top = text_grob(paste(fig.title, feature.indexes), face = "bold", size = m.font.size*1.2))
      save.fig(fig = full.figure2, save.path = figure.output.folder, save.name = paste(fig.title, "(", feature.indexes, ") 2.jpeg", sep = ""), save.width = 60, save.height = 40, save.dpi = 400)
    }
  }
}

# combined function of visualizing feature distribution with scaled density plots and boxplots, as well as between group differences
# target.df: a data.frame contains variables and a group label column
# selected.variabels: names of variables that you want to visualize
# log.trans.marks: an array with the same length as selected.variabels, which marks whether log-transformation is required or not
# group.label.name: a name of the group label column
# group.color.map: color array for group label, which should has the same length as the factors of the group label column
# m.font.size: font size in the figure
# figure.output.folder: path to save the figure
# fig.title: title of the figure
# n.plots.per.fig: number of subplots in the figure
# n.plots.per.row: number of subplots in a row
# fig.width: width of the final figure
# fig.height: height of the final figure
show.features.with.box.density.plots <- function(target.df, selected.variabels, feature.name.df, log.trans.marks, group.label.name, group.color.map, m.font.size, figure.output.folder, fig.title,
                                                 n.plots.per.fig, n.plots.per.row, fig.width, fig.height){
  group.levels <-length(unique(target.df[[group.label.name]]))
  
  target.df <- subset(target.df, select=c(group.label.name, selected.variabels))
  
  if (is.null(feature.name.df)){
    sub.fig.titles <- selected.variabels
    for (log.n in 1:length(log.trans.marks)) {
      log.required <- log.trans.marks[log.n]
      if (log.required){
        target.df[[selected.variabels[log.n]]] <- log(target.df[[selected.variabels[log.n]]]+0.01)
        sub.fig.titles[log.n] <- paste("Log", sub.fig.titles[log.n])
      }
    }
  } else {
    sub.fig.titles <- c()
    for (n.feature in 1:nrow(feature.name.df)) {
      log.required <- log.trans.marks[n.feature]
      if (log.required){
        sub.fig.titles <- c(sub.fig.titles, paste("Log", feature.name.df$Name[n.feature], feature.name.df$Group[n.feature], feature.name.df$Game[n.feature]))
      } else {
        sub.fig.titles <- c(sub.fig.titles, paste(feature.name.df$Name[n.feature], feature.name.df$Group[n.feature], feature.name.df$Game[n.feature]))
      }
    }
  }
  
  m.theme1 <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                    plot.title = element_textbox_simple(size = m.font.size*0.5, face="bold"),
                    axis.text.y = element_text(size = m.font.size, color = "black"),
                    axis.title.y = element_blank(),
                    axis.text.x =element_text(size = m.font.size, color = "black"),
                    axis.title.x = element_blank(),
                    legend.text = element_text(size = m.font.size, color = "black"),
                    panel.grid.major.x = element_blank(), # add horizontal grid
                    panel.grid.major.y = element_blank(), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_rect(fill = "white"), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "none")
  m.theme.others <- theme(text = element_text(size = m.font.size,  family="sans", color = "black"),
                          plot.title = element_textbox_simple(size = m.font.size*0.5, face="bold"),
                          axis.text.y = element_blank(),
                          axis.title.y = element_blank(),
                          axis.text.x =element_text(size = m.font.size, color = "black"),
                          axis.title.x = element_blank(),
                          legend.text = element_text(size = m.font.size, color = "black"),
                          panel.grid.major.x = element_blank(), # add horizontal grid
                          panel.grid.major.y = element_blank(), # remove vertical grid
                          panel.grid.minor = element_blank(), # remove grid
                          panel.background = element_rect(fill = "white"), # remove background
                          axis.line = element_line(colour = "black"), # draw axis line in black
                          legend.position = "none")
  
  m.fig.list <- vector(mode = "list", length = n.plots.per.fig)
  for (var.n in 1:length(selected.variabels)) {
    var.name <- selected.variabels[var.n]
    per.var.df <-  subset(target.df, select=c(group.label.name, var.name))
    names(per.var.df) <- c("Group", "Value")
    
    max.value <- max(per.var.df$Value)
    mean.value <- mean(per.var.df$Value)
    min.value <- min(per.var.df$Value)
    range.value <- max.value - min.value
    
    
    
    stat.test <- compare_means(Value~Group, data = per.var.df, method = "kruskal.test")
    signif.text <- stat.test$p.signif[1]
    if (signif.text=="ns"){
      signif.text.size <- m.font.size/.pt
      vjust.pos <- 0.5
    } else {
      signif.text.size <- m.font.size/.pt*1.5
      vjust.pos <- 1
    }
    
    fig.out <- ggplot(data = per.var.df, aes(x=Group, y=Value, color=Group))+
      geom_boxplot()+
      geom_density(aes(y=Value, x=..scaled..*group.levels+group.levels+0.5, color=Group), alpha=0.8)+
      geom_point(aes(x=group.levels*2+1, y=Value), color="white")+
      #stat_compare_means(method = "kruskal.test", label.x = 2.5, label.y = max.value+0.1*range.value, hjust=1, vjust = 0.5, label = "p.signif", size=m.font.size/.pt*1.5)+
      stat_summary(fun = "mean", geom = "point", size=2)+
      annotate("segment", x = 1, xend = group.levels, y = max.value+0.05*range.value, yend = max.value+0.05*range.value, colour = "black") +
      annotate("segment", x = 1, xend = 1, y = max.value+0.02*range.value, yend = max.value+0.05*range.value, colour = "black") +
      annotate("segment", x = group.levels, xend = group.levels, y = max.value+0.02*range.value, yend = max.value+0.05*range.value, colour = "black") +
      annotate("text", x = (1+group.levels)/2, y = max.value+0.1*range.value, label=signif.text, colour = "black", size=signif.text.size, angle=90, vjust=vjust.pos, hjust=0.5) +
      labs(title = sub.fig.titles[var.n])+
      #ggtitle(sub.fig.titles[var.n]) +
      scale_color_manual(values = group.color.map)+
      scale_y_continuous(limits = c(min.value-0.05*range.value,  max.value+0.1*range.value) )+
      coord_flip()
    if (var.n==1){
      fig.out <- fig.out+m.theme1
    } else {
      fig.out <- fig.out+m.theme.others
    }
    print(fig.out)
    m.fig.list[[var.n]] <- fig.out
  }
  
  full.figure <- ggarrange(plots = m.fig.list, ncol = n.plots.per.row, top = text_grob(fig.title, face = "bold", size = m.font.size*1.2))
  save.fig(fig = full.figure, save.path = figure.output.folder, save.name = paste(fig.title, ".jpeg", sep = ""), save.width = fig.width, save.height = fig.height, save.dpi = 400)
  
}

## a function that converts ns/*/**/***/**** to integar 0, 1, 2, 3, 4
transf.signif.level.to.value <- function(signif.level){
  if (is.na(signif.level)|is.null(signif.level)|signif.level==""|signif.level=="ns"){
    return(0)
  } else {
    if  (signif.level=="*"){
      return(1)
    } else if  (signif.level=="**"){
      return(2)
    } else if  (signif.level=="***"){
      return(3)
    } else if  (signif.level=="****"){
      return(4)
    }   
  }
}




