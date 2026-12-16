# Feature association analysis: Figure 5 and Supplementary Figure 1
# Study: FRIDs exposure and sensor-derived functional signatures in diabetes.
# Run cohort_analysis_v1.R first. No original clinical workbook is required.
# Exploratory analyses use nominal p < 0.05; no multiplicity correction.
# Input files contain participant-level information and must remain restricted.

# 1. Configuration ------------------------------------------------------------
Script.Name <- "feature_association_analysis_v1"
workspace.root <- 'D:/Workspace/local_dev/paper repositories/FRIDs-Game-Based-Assessment'
local.workspace <- file.path(workspace.root, "local_workspace")
func.scripts.path <- file.path(workspace.root, "scripts", "my_functional_scripts")
data.path <- file.path(workspace.root, "data")
pat.data.save.path <- file.path(workspace.root, "outcomes", "cohort.xlsx")
game.folder <- data.path
output.folder <- file.path(workspace.root, "outcomes", "feature_associations")
if (!dir.exists(output.folder)) {
  dir.create(output.folder, recursive = TRUE, showWarnings = TRUE)
}
suppl.fig1.ppt.path <- file.path(output.folder, "Suppl_Figure_1.pptx")
fig5.ppt.path <- file.path(output.folder, "Figure_5.pptx")
fig5.selected.ppt.path <- file.path(output.folder, "Figure_5_selected_panels.pptx")
save.as.image.in.ppt <- F

# 2. Load helper scripts ------------------------------------------------------
# Keep the original source order, including helpers with unverified indirect dependencies.
source(file.path(func.scripts.path, "my_global_functions.R"))
source(file.path(func.scripts.path, "my_libraries.R"))
source(file.path(func.scripts.path, "R_intergroup_diff_test_functions.R"))
source(file.path(func.scripts.path, "iq_game_feature_extraction_v1.R"))
source(file.path(func.scripts.path, "my_ggplot_themes.R"))
source(file.path(func.scripts.path, "AI_model_training.R"))
source(file.path(func.scripts.path, "feature_selection_helper.R"))

# Check that the required input files are present before analysis.
required.input.files <- c(pat.data.save.path, file.path(game.folder, c(
  "AC_sit_features.csv", "BFR_sit_features.csv", "BFL_sit_features.csv",
  "CP_sit_features.csv", "IJ_sit_features.csv"
)))
if (any(!file.exists(required.input.files))) {
  stop("Missing required input file(s): ",
       paste(required.input.files[!file.exists(required.input.files)], collapse = "; "))
}

# Forest plot theme
text.font.size <- 8
OR.theme <- theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
                  plot.title = element_text(size = text.font.size*1.2, face="bold"),
                  axis.text.x = element_text(size = text.font.size, color = "black"),
                  axis.title.x = element_text(size = text.font.size, color = "black", face="bold"),
                  axis.text.y = element_text(size = text.font.size*0.8, color = "black"),
                  axis.title.y = element_text(size = text.font.size, color = "black", face="bold"),
                  strip.text = element_text(size = text.font.size, color = "black", face="bold"),
                  legend.text = element_text(size = text.font.size, color = "black"),
                  panel.grid.major = element_line(colour = "#ffffff"), # add horizontal grid
                  panel.grid.minor = element_blank(), # remove grid
                  panel.background = element_rect(fill = "#eeeeee"), # remove background
                  axis.line = element_line(colour = "black"), # draw axis line in black
                  legend.position = "right",
                  strip.placement = "outside")

# 3. Load cohort characteristics (brief list, worksheet 2) --------
pat.df <- read.xlsx2(file=pat.data.save.path, sheetIndex = 2)

# Preserve the original clinical variable types and factor reference levels.
pat.df$PatFRIDsGroup <- factor(pat.df$PatFRIDsGroup, levels = c("w/o FRIDs", "with FRIDs"))
pat.df$Falls <- factor(pat.df$Falls, levels = c("w/o falls", "with falls"))
pat.df$Sex <- factor(pat.df$Sex, levels = c("Male", "Female"))
pat.df$Age <- as.numeric(pat.df$Age)
pat.df$BMI <- as.numeric(pat.df$BMI)
pat.df$DiabetesType <- factor(pat.df$DiabetesType, levels = c("Type 1", "Type 2"))
pat.df$DiabetesDuration <- as.numeric(pat.df$DiabetesDuration)
pat.df$C03 <- factor(pat.df$C03, levels = c("w/o C03", "with C03"))
pat.df$G04 <- factor(pat.df$G04, levels = c("w/o G04", "with G04"))
pat.df$N06 <- factor(pat.df$N06, levels = c("w/o N06", "with N06"))

pat.df.report.bet.FRIDs <-  build.df.summary(target.df = pat.df, group.label.name = "PatFRIDsGroup",  skip.column.names = c("PatientId", "C03", "G04", "N06", "N02", "N05or03"), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)

pat.df.report.bet.Falls <-  build.df.summary(target.df = pat.df, group.label.name = "Falls",  skip.column.names = c("PatientId", "C03", "G04", "N06", "N02", "N05or03"), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)

# 4. Load and merge first-session game features --------
AC.features <- read.csv(paste(game.folder, "AC_sit_features.csv",  sep = "/"), header = T)
BFR.features <- read.csv(paste(game.folder, "BFR_sit_features.csv",  sep = "/"), header = T)
BFL.features <- read.csv(paste(game.folder, "BFL_sit_features.csv",  sep = "/"), header = T)
CP.features <- read.csv(paste(game.folder, "CP_sit_features.csv",  sep = "/"), header = T)
IJ.features <- read.csv(paste(game.folder, "IJ_sit_features.csv",  sep = "/"), header = T)

# Check the expected file structure without changing the original column selection.
for (game.input.name in c("AC.features", "BFR.features", "BFL.features",
                          "CP.features", "IJ.features")) {
  game.input.df <- get(game.input.name)
  if (ncol(game.input.df) < 17L || names(game.input.df)[1] != "ProbandId" ||
      !"SessionNo" %in% names(game.input.df)) {
    stop("Unexpected feature-file structure: ", game.input.name)
  }
  game.input.ids <- game.input.df$ProbandId[which(game.input.df$SessionNo == 1)]
  if (anyDuplicated(game.input.ids)) {
    warning("Duplicate first-session IDs in ", game.input.name,
            "; original merge behavior retained.")
  }
}
if (anyDuplicated(pat.df$PatientId)) {
  warning("Duplicate PatientId values in cohort worksheet; original merge retained.")
}
features.df <- merge(AC.features[AC.features$SessionNo==1, c(1, 17:ncol(AC.features))], BFR.features[BFR.features$SessionNo==1, c(1, 17:ncol(BFR.features))], by="ProbandId", all = F)
features.df <- merge(features.df, BFL.features[BFL.features$SessionNo==1, c(1, 17:ncol(BFL.features))], by="ProbandId", all = F)
features.df <- merge(features.df, CP.features[CP.features$SessionNo==1, c(1, 17:ncol(CP.features))], by="ProbandId", all = F)
features.df <- merge(features.df, IJ.features[IJ.features$SessionNo==1, c(1, 17:ncol(IJ.features))], by="ProbandId", all = F)
names(features.df)[1] <- "PatientId"
features.df <- merge(pat.df[, c("PatientId", "PatFRIDsGroup", "Falls", "Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration")], features.df, by="PatientId", all = F)

names(features.df)[2:3] <- c("FRIDs.Group", "Falls.Group")
features.df$FRIDs.Group <- factor(features.df$FRIDs.Group, levels = c("w/o FRIDs", "with FRIDs"))

features.df$Falls.Group <- factor(features.df$Falls.Group, levels = c("w/o falls", "with falls"))

# 5. Logistic regression helper --------
message("Merged cohort: ", nrow(features.df), " rows; ",
        ncol(features.df) - 8L, " candidate feature columns.")
build.logistic.regression <- function(df, target.var, skip.vars, covariate.vars, only.return.signif.tab, debug.activated, use.logistf.model){
  if (is.null(df) || nrow(df)<1){
    print("invalid df, stop")
    return()
  }
  if (sum(is.na(df))>0){
    print("Rows with missing values will be excluded from regression analysis")
    print(colSums(is.na(df)))
    df <- na.omit(df)
  }
  if (!target.var %in% names(df)){
    print(paste("target name [", target.var, "] is not included in the df, stop!"))
    return()
  }

  if (missing(covariate.vars)){
    covariate.vars <- c()
  }

  test.vars <-  setdiff(names(df), c(target.var, skip.vars, covariate.vars))
  df <- subset(df, select=c(target.var, setdiff(names(df), c(target.var, skip.vars))))
  names(df)[1] <- "Outcome"
  if (!is.factor(df$Outcome)){
    df$Outcome <- factor(df$Outcome)
  }

  final.covarites <- c()
  for (cova in covariate.vars) {
    if (cova %in% names(df)){
      final.covarites <- c(final.covarites, cova)
      if (length(unique(df[[cova]]))<5){
        df[[cova]] <- as.factor(df[[cova]])
      }
    }
  }

  if (missing(only.return.signif.tab)){
    only.return.signif.tab <- F
  }

  if (missing(debug.activated)){
    debug.activated <- F
  }

  library(broom)
  library(dplyr)
  output <- data.frame()
  skip.vars <- c()
  for (n.var in 1:length(test.vars)) {
    var.name <- test.vars[n.var]
    reg.df <- subset(df, select=c("Outcome", final.covarites, var.name))
    if (length(unique(reg.df[[var.name]]))<5){
      reg.df[[var.name]] <- as.factor(reg.df[[var.name]])
    }
    print(paste(n.var, var.name))

    if (use.logistf.model){
      # Firth logistic regression (retained helper option; not used in this study output).
      model.firth <- logistf(Outcome ~ ., data = reg.df)

      # Extract coefficients, confidence limits and p-values.
      coefficients <- summary(model.firth)$coefficients
      ci.lower <- summary(model.firth)$ci.lower
      ci.upper <- summary(model.firth)$ci.upper
      p.values <- summary(model.firth)$prob
      vars.name <- summary(model.firth)$terms

      # Convert log-odds coefficients and confidence limits to odds ratios.
      odds.ratio <- exp(coefficients)  # OR 是回归系数的指数
      conf.low <- exp(ci.lower)  # 置信区间下限
      conf.high <- exp(ci.upper)  # 置信区间上限

      # Assemble the Firth model results.
      firth_results <- data.frame(
        var = vars.name,
        coef = coefficients,
        p_value = p.values,
        OR = odds.ratio,
        conf.low = conf.low,
        conf.high = conf.high
      )

      # Format p-values.
      firth_results$p.format <- sapply(firth_results$p_value, format.p.value)
      firth_results$p.signif <- sapply(firth_results$p_value, convert.p.value.to.signif)

      # Append Firth results to the output table.
      firth_results$VarIndex <- n.var
      firth_results$VarName <- var.name
      firth_results$Target <- T
      firth_results$Target[1:(length(final.covarites)+1)] <- F
      rownames(firth_results) <- seq(1, nrow(firth_results), 1)
      output <- rbind(output, firth_results)

      if (debug.activated) {
        print(firth_results)
        print("-----------------------------------------------------------------------------------------------------------")
      }

    } else {
      model.fit <- glm(Outcome~., family = binomial(link = "logit"), data = reg.df)

      coff.df <- tidy(model.fit)
      names(coff.df)[1] <- "var"
      coff.df$p.format <- sapply(coff.df$p.value, format.p.value)
      coff.df$p.signif <- sapply(coff.df$p.value, convert.p.value.to.signif)

      if (sum(is.na(confint(model.fit)))>0||sum(is.na(coef(model.fit)))>0){
        skip.vars <- c(skip.vars, var.name)
      } else {
        odds.ratio.df <- as.data.frame(cbind(exp(coef(model.fit)), exp(confint(model.fit))))
        names(odds.ratio.df) <- c("or", "conf.low", "conf.high")
        odds.ratio.df <- cbind(data.frame(var=rownames(odds.ratio.df)), odds.ratio.df)
        odds.ratio.df[, -1] <- sapply(odds.ratio.df[, -1], round, 2)

        fit.out.df <- merge(coff.df, odds.ratio.df, by="var", all = F)
        fit.out.df.sorted <- fit.out.df[order(match(fit.out.df$var, coff.df$var)), ]
        fit.out.df.sorted$VarIndex <- n.var
        fit.out.df.sorted$VarName <- var.name
        fit.out.df.sorted$Target <- T
        fit.out.df.sorted$Target[1:(length(final.covarites)+1)] <- F
        rownames(fit.out.df.sorted) <- seq(1, nrow(fit.out.df.sorted), 1)
        output <- rbind(output, fit.out.df.sorted)
        if (debug.activated){
          print(fit.out.df.sorted)
          print("-----------------------------------------------------------------------------------------------------------")
        }
      }
    }
  }

  if (length(skip.vars)>0){
    print(paste("Warning: ", length(skip.vars), "variables were excluded for the regression analysis due to NA values from OR or CI calculation!!"))
    print(skip.vars)
  }

  if (only.return.signif.tab){
    return(output)
  } else {
    return(output)
  }
}

# 6. Feature filtering (within game; original threshold 0.75) --------
Check.Independent.Features <- T
correlation.cutoff <- 0.75

if (Check.Independent.Features){
  features.df.clean <- features.df[, 1:8]
  for(keywords in c("AC", "BF", "CP", "IJ")){
    features.df.filtered <- filter.out.zero.variance.features(features.df[, grepl(keywords, names(features.df), fixed=TRUE)])
    features.df.less.corr <- remove.correlated.attributes(features.df.filtered, correlation.cutoff)
    features.df.clean <- cbind(features.df.clean, features.df.less.corr)
  }

} else {
  features.df.clean <- features.df[, 1:8]
  for(keywords in c("AC", "BF", "CP", "IJ")){
    features.df.filtered <- filter.out.zero.variance.features(features.df[, grepl(keywords, names(features.df), fixed=TRUE)])
    features.df.clean <- cbind(features.df.clean, features.df.filtered)
  }
}

# 7. Separate adjusted logistic regression models --------
message("Retained feature columns: ", ncol(features.df.clean) - 8L,
        "; complete cases across the regression input: ",
        sum(complete.cases(features.df.clean)), "/", nrow(features.df.clean))
FRIDs.adj.reg <- build.logistic.regression(features.df.clean, target.var = "FRIDs.Group", skip.vars = c("PatientId", "Falls.Group"), covariate.vars = c("Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration"), only.return.signif.tab = F, use.logistf.model=F)
FRIDs.adj.reg3 <- FRIDs.adj.reg[FRIDs.adj.reg$Target==TRUE & FRIDs.adj.reg$p.value<0.05, ]
FRIDs.adj.reg3$Class <- "FRIDs"
FRIDs.adj.reg3 <- subset(FRIDs.adj.reg3, or!=Inf & conf.low!=Inf & conf.high!=Inf)

Falls.adj.reg <- build.logistic.regression(features.df.clean, target.var = "Falls.Group", skip.vars = c("PatientId", "FRIDs.Group"), covariate.vars = c("Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration"), only.return.signif.tab = F, use.logistf.model=F)
Falls.adj.reg3 <- Falls.adj.reg[Falls.adj.reg$Target==TRUE & Falls.adj.reg$p.value<0.05, ]
Falls.adj.reg3$Class <- "Falls"
Falls.adj.reg3 <- subset(Falls.adj.reg3, or!=Inf & conf.low!=Inf & conf.high!=Inf)

# Identify features significant in both adjusted model sets.
shared.features <- intersect(FRIDs.adj.reg3$var, Falls.adj.reg3$var)

reg.df <- rbind(FRIDs.adj.reg3, Falls.adj.reg3)

# 8. Supplementary Figure 1: forest plots --------
plot.df <- reg.df
plot.var.df <- get.feature.full.info.V2(plot.df$var)
plot.df <- cbind(plot.df, plot.var.df)
plot.df$Info <- paste(plot.df$Name, ", ", plot.df$Group, " ", plot.df$Unit, sep = "")
library(stringr)
plot.df$No <- factor(plot.df$VarIndex)
plot.df$Game <- factor(plot.df$Game, levels = c("AC", "BF", "CP", "IJ"))
plot.df$Class <- factor(plot.df$Class, levels = c("FRIDs", "Falls"))

OR.fig.title <- "Game-based risk factors for Falls and FRIDs"

# Initial forest plot (before additional display filtering).
OR.fig <- ggplot(plot.df, aes(x = Info, y = or)) +
  geom_point(size=0.8) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_hline(yintercept = 1, linetype = "dashed", color="#444444") +
  scale_y_log10()+
  coord_flip() +
  facet_grid(Game~Class, scales = "free", space = "free", switch = "y")+
  labs(title = OR.fig.title,
       y = "Log10 (Odds Ratio)",
       x = "Fall Risk Factor") +
  OR.theme

max.or <- 1000
min.or <- 0.001
plot.df <- reg.df[reg.df$or!=0&reg.df$conf.high<max.or&reg.df$conf.low>min.or, ]
plot.var.df <- get.feature.full.info.V2(plot.df$var)
plot.df <- cbind(plot.df, plot.var.df)
plot.df$Info <- paste(plot.df$Name, ", ", plot.df$Group, " ", plot.df$Unit, sep = "")
library(stringr)
plot.df$No <- factor(plot.df$VarIndex)
plot.df$Game <- factor(plot.df$Game, levels = c("AC", "BF", "CP", "IJ"))
plot.df$Class <- factor(plot.df$Class, levels = c("FRIDs", "Falls"))
suppl.fig1.plot.data <- plot.df

OR.fig.title <- "Game-based risk factors for Falls and FRIDs"

# Publication forest plot with the original OR and CI display limits.
OR.fig2 <- ggplot(plot.df, aes(x = Info, y = or)) +
  geom_point(size=0.8) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_hline(yintercept = 1, linetype = "dashed", color="#444444") +
  scale_y_log10(limits=c(min.or, max.or), breaks=c(0.01, 0.1, 1, 10, 100), labels=c(0.01, 0.1, 1, 10, 100))+
  coord_flip() +
  facet_grid(Game~Class, scales = "free", space = "free", switch = "y")+
  labs(title = OR.fig.title,
       y = "Log10 (Odds Ratio)",
       x = "Fall Risk Factor") +
  OR.theme

save.fig.to.pptx(OR.fig, suppl.fig1.ppt.path, F, T, img.width = 7, img.height = 9.5, save.as.image.in.ppt)
save.fig.to.pptx(OR.fig2, suppl.fig1.ppt.path, T, T, img.width = 6, img.height = 9, save.as.image.in.ppt)

# 9. Unadjusted between-group feature comparisons --------
features.bet.Falls <-  build.df.summary(target.df = features.df.clean, group.label.name = "Falls.Group",  skip.column.names = c("PatientId", "FRIDs.Group", "Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration"), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)
features.bet.Falls.signif <- subset(features.bet.Falls, P<0.05)
features.bet.Falls.signif$Correlated <- "Falls"
names(features.bet.Falls.signif)[1:3] <- c("Var", "posi", "nega")

features.bet.FRIDs <-  build.df.summary(target.df = features.df.clean, group.label.name = "FRIDs.Group",  skip.column.names = c("PatientId", "Falls.Group", "Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration"), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)
features.bet.FRIDs.signif <- subset(features.bet.FRIDs, P<0.05)
features.bet.FRIDs.signif$Correlated <- "FRIDs"
names(features.bet.FRIDs.signif)[1:3] <- c("Var", "posi", "nega")

# 10. Figure 5A: feature overlap matrix --------
bet.FRIDs.Falls.shared.features <- intersect(features.bet.FRIDs.signif$Var[-1], features.bet.Falls.signif$Var[-1])

features.bet.merge <- rbind(features.bet.Falls.signif[-1, c(1:3, 5:7, ncol(features.bet.Falls.signif))], features.bet.FRIDs.signif[-1,  c(1:3, 5:7, ncol(features.bet.FRIDs.signif))])
features.bet.merge$Type <- features.bet.merge$Correlated
features.bet.merge[features.bet.merge$Var%in%bet.FRIDs.Falls.shared.features, "Correlated"] <- "Shared"
feature.info <- get.feature.full.info.V2(features.bet.merge$Var)
names(feature.info)[1] <- "Var"

features.bet.merge2 <- merge(features.bet.merge, feature.info, by="Var", all = F)
features.bet.merge2$VarLabel <- paste(features.bet.merge2$Name, features.bet.merge2$Unit)
features.bet.merge2$Correlated <- factor(features.bet.merge2$Correlated, levels = c("FRIDs", "Falls", "Shared"))

features.bet.merge2$Group <- factor(features.bet.merge2$Group, levels = c("Task1", "Task2", "Task3", "Task4", "Task5", "Task6", "Task7", "Task8", "Task9", "Task10", "Task11", "Task12", "Task13", "Task14", "Task15", "Task16",
                                                                          "TCL1", "TCL2", "TCL3", "TCL4", "TCL5", "TCL6", "TCR1", "TCR2", "TCR3", "TCR4", "TCR5", "TCR6", "TCB1", "TCB2", "TCB3"))
fig1 <- ggplot(features.bet.merge2, aes(x = Group, y = Var, color=Correlated)) +
  geom_point(size=1.2)+
  scale_x_discrete(guide = guide_axis(n.dodge = 2))+
  scale_y_discrete(labels=features.bet.merge2$VarLabel)+
  facet_grid(Game~Correlated, scales="free", space="free", switch = "y")+
  labs(title = "game features correlated with fall history and FRIDs use")+
  xlab(label = "Task/Task combination")+
  ylab(label = "Game feature")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.text.x = element_text(size = text.font.size, color = "black", angle = 90, vjust = 0.5, hjust = 0.5),
        axis.title.x = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        axis.title.y = element_text(size = text.font.size, color = "black", face="bold"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(colour = "#eeeeee"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "none",
        strip.placement = "outside")
print(fig1)
save.fig.to.pptx(fig1, fig5.ppt.path, F, T, img.width = 7, img.height = 12, save.as.image.in.ppt)

fig2 <- ggplot(features.bet.merge2, aes(x = Group, y = VarLabel, color=Correlated)) +
  geom_point(size=1.2)+
  scale_x_discrete(guide = guide_axis(n.dodge = 2))+
  facet_grid(Game~Correlated, scales="free", space="free", switch = "y")+
  labs(title = "game features correlated with fall history and FRIDs use")+
  xlab(label = "Task/Task combination")+
  ylab(label = "Game feature")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.text.x = element_text(size = text.font.size, color = "black", angle = 90, vjust = 0.5, hjust = 0.5),
        axis.title.x = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        axis.title.y = element_text(size = text.font.size, color = "black", face="bold"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(colour = "#eeeeee"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "none",
        strip.placement = "outside")
print(fig2)
save.fig.to.pptx(fig2, fig5.ppt.path, T, T, img.width = 7.2, img.height = 6, save.as.image.in.ppt)

# 11. Figure 5B–E: raincloud plots (all candidate features) --------
# Identify the published example panels by their original feature metadata.
# If a name is absent or ambiguous, warn rather than select a substitute.
panel.spec <- data.frame(
  Panel = c("B", "C_FRIDs", "C_Falls", "D", "E_FRIDs", "E_Falls"),
  Game = c("AC", "AC", "AC", "BF", "IJ", "IJ"),
  Task = c("TCR6", "Task2", "Task2", "TCL4", "Task15", "Task15"),
  Feature = c("Anticipation time", "Final virtual distance", "Final virtual distance",
              "Virtual deviation of ideal flying route", "Deviation from ideal pressure",
              "Deviation from ideal pressure"),
  Category = c("FRIDs", "Shared", "Shared", "Falls", "Shared", "Shared"),
  GroupVariable = c("FRIDs.Group", "FRIDs.Group", "Falls.Group", "Falls.Group",
                    "FRIDs.Group", "Falls.Group"),
  stringsAsFactors = FALSE
)
panel.spec$Var <- NA_character_
for (panel.i in seq_len(nrow(panel.spec))) {
  panel.matches <- unique(as.character(features.bet.merge2$Var[
    which(as.character(features.bet.merge2$Game) == panel.spec$Game[panel.i] &
          as.character(features.bet.merge2$Group) == panel.spec$Task[panel.i] &
          tolower(trimws(as.character(features.bet.merge2$Name))) ==
            tolower(panel.spec$Feature[panel.i]) &
          as.character(features.bet.merge2$Correlated) == panel.spec$Category[panel.i])
  ]))
  if (length(panel.matches) == 1L && !is.na(panel.matches[1])) {
    panel.spec$Var[panel.i] <- panel.matches[1]
  } else {
    warning("Published panel ", panel.spec$Panel[panel.i],
            " has ", length(panel.matches), " matching feature IDs; check feature metadata.")
  }
}
published.panel.plots <- list()
test.vars <- features.bet.merge2[features.bet.merge2$Correlated=="FRIDs", "Var"]
group.labels <- c("FRIDs.Group")
for (test.var in test.vars) {
  for (group.label in group.labels) {
    test.df <- subset(features.df.clean, select=c(test.var, group.label))
    names(test.df) <- c("Var", "Group")
    test.df$GroupNum <- as.numeric(test.df$Group)
    test.var.info <- get.feature.full.info.V2(test.var)
    test.var.info$Description <- paste(test.var.info$Name[1], " (", test.var.info$Game[1], ", ", test.var.info$Group[1], ")", sep = "")

    p.value.pos.y <- max(test.df$Var) + 0.2*(max(test.df$Var)-min(test.df$Var))
    p.underline.pos.y <- max(test.df$Var) + 0.1*(max(test.df$Var)-min(test.df$Var))

    var.fig <- ggplot(data = test.df, aes(x=Group, y=Var, fill=Group, color=Group))+
      geom_half_violin(side = "r", color=NA, alpha=0.35) +
      geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
      geom_point(aes(x=GroupNum-0.3), position = position_jitter(width = 0.1, height = 0.1, seed = 1), alpha=0.7)+
      stat_summary(fun=mean, geom="point", shape=20, size=1.2, color="black", fill="black") +
      scale_color_manual(values = c("#aaaaaa", "#F8766D"))+
      scale_fill_manual(values = c("#aaaaaa", "#F8766D"))+
      annotate("segment", x = 1, xend = length(levels(test.df$Group)), y = p.underline.pos.y, yend =  p.underline.pos.y, colour = "black", linewidth=0.6) +
      stat_compare_means(aes(label = paste0("p = ", after_stat(p.format))), label.x = 1.5, label.y = p.value.pos.y, vjust = 0.5, hjust=0.5, size=text.font.size/.pt)+
      xlab(label = group.label)+
      ylab(label = test.var.info$Unit[1])+
      labs(title = paste("FRIDs", test.var.info$Description[1]))+
      theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
            plot.title = element_text(size = text.font.size*1.2, face="bold"),
            axis.title = element_text(size = text.font.size, color = "black", face="bold"),
            axis.text = element_text(size = text.font.size, color = "black"),
            strip.text = element_text(size = text.font.size, color = "black", face="bold"),
            legend.text = element_text(size = text.font.size, color = "black"),
            panel.grid.major = element_blank(), # add horizontal grid
            panel.grid.minor = element_blank(), # remove grid
            panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
            axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
            legend.position = "none")
    print(var.fig)
    save.fig.to.pptx(var.fig, fig5.ppt.path, T, T, img.width = 2.4, img.height = 2.4, F)
    panel.matches <- which(!is.na(panel.spec$Var) &
                           panel.spec$Var == as.character(test.var) &
                           panel.spec$GroupVariable == group.label &
                           panel.spec$Category == "FRIDs")
    for (panel.i in panel.matches) {
      published.panel.plots[[panel.spec$Panel[panel.i]]] <- var.fig
    }

  }
}

# Falls-only feature plots --------
test.vars <- features.bet.merge2[features.bet.merge2$Correlated=="Falls", "Var"]
group.labels <- c("Falls.Group")
for (test.var in test.vars) {
  for (group.label in group.labels) {
    test.df <- subset(features.df.clean, select=c(test.var, group.label))
    names(test.df) <- c("Var", "Group")
    test.df$GroupNum <- as.numeric(test.df$Group)
    test.var.info <- get.feature.full.info.V2(test.var)
    test.var.info$Description <- paste(test.var.info$Name[1], " (", test.var.info$Game[1], ", ", test.var.info$Group[1], ")", sep = "")

    p.value.pos.y <- max(test.df$Var) + 0.2*(max(test.df$Var)-min(test.df$Var))
    p.underline.pos.y <- max(test.df$Var) + 0.1*(max(test.df$Var)-min(test.df$Var))

    var.fig <- ggplot(data = test.df, aes(x=Group, y=Var, fill=Group, color=Group))+
      geom_half_violin(side = "r", color=NA, alpha=0.35) +
      geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
      geom_point(aes(x=GroupNum-0.3), position = position_jitter(width = 0.1, height = 0.1, seed = 1), alpha=0.7)+
      stat_summary(fun=mean, geom="point", shape=20, size=1.2, color="black", fill="black") +
      scale_color_manual(values = c("#aaaaaa", "#00BA38"))+
      scale_fill_manual(values = c("#aaaaaa", "#00BA38"))+
      annotate("segment", x = 1, xend = length(levels(test.df$Group)), y = p.underline.pos.y, yend =  p.underline.pos.y, colour = "black", linewidth=0.6) +
      stat_compare_means(aes(label = paste0("p = ", after_stat(p.format))), label.x = 1.5, label.y = p.value.pos.y, vjust = 0.5, hjust=0.5, size=text.font.size/.pt)+
      xlab(label = group.label)+
      ylab(label = test.var.info$Unit[1])+
      labs(title = paste("Falls", test.var.info$Description[1]))+
      theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
            plot.title = element_text(size = text.font.size*1.2, face="bold"),
            axis.title = element_text(size = text.font.size, color = "black", face="bold"),
            axis.text = element_text(size = text.font.size, color = "black"),
            strip.text = element_text(size = text.font.size, color = "black", face="bold"),
            legend.text = element_text(size = text.font.size, color = "black"),
            panel.grid.major = element_blank(), # add horizontal grid
            panel.grid.minor = element_blank(), # remove grid
            panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
            axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
            legend.position = "none")
      print(var.fig)
      save.fig.to.pptx(var.fig, fig5.ppt.path, T, T, img.width = 2.4, img.height = 2.4, F)
    panel.matches <- which(!is.na(panel.spec$Var) &
                           panel.spec$Var == as.character(test.var) &
                           panel.spec$GroupVariable == group.label &
                           panel.spec$Category == "Falls")
    for (panel.i in panel.matches) {
      published.panel.plots[[panel.spec$Panel[panel.i]]] <- var.fig
    }

  }
}

# Shared feature plots (both grouping variables) --------
test.vars <- bet.FRIDs.Falls.shared.features
group.labels <- c("Falls.Group", "FRIDs.Group")
for (test.var in test.vars) {
  for (group.label in group.labels) {
    test.df <- subset(features.df.clean, select=c(test.var, group.label))
    names(test.df) <- c("Var", "Group")
    test.df$GroupNum <- as.numeric(test.df$Group)
    test.var.info <- get.feature.full.info.V2(test.var)
    test.var.info$Description <- paste(test.var.info$Name[1], " (", test.var.info$Game[1], ", ", test.var.info$Group[1], ")", sep = "")

    p.value.pos.y <- max(test.df$Var) + 0.2*(max(test.df$Var)-min(test.df$Var))
    p.underline.pos.y <- max(test.df$Var) + 0.1*(max(test.df$Var)-min(test.df$Var))

    var.fig <- ggplot(data = test.df, aes(x=Group, y=Var, fill=Group, color=Group))+
      geom_half_violin(side = "r", color=NA, alpha=0.35) +
      geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
      geom_point(aes(x=GroupNum-0.3), position = position_jitter(width = 0.1, height = 0.1, seed = 1), alpha=0.7)+
      stat_summary(fun=mean, geom="point", shape=20, size=1.2, color="black", fill="black") +
      scale_color_manual(values = c("#aaaaaa", "#619CFF"))+
      scale_fill_manual(values = c("#aaaaaa", "#619CFF"))+
      annotate("segment", x = 1, xend = length(levels(test.df$Group)), y = p.underline.pos.y, yend =  p.underline.pos.y, colour = "black", linewidth=0.6) +
      stat_compare_means(aes(label = paste0("p = ", after_stat(p.format))), label.x = 1.5, label.y = p.value.pos.y, vjust = 0.5, hjust=0.5, size=text.font.size/.pt)+
      xlab(label = group.label)+
      ylab(label = test.var.info$Unit[1])+
      labs(title = paste("Shared", test.var.info$Description[1]))+
      theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
            plot.title = element_text(size = text.font.size*1.2, face="bold"),
            axis.title = element_text(size = text.font.size, color = "black", face="bold"),
            axis.text = element_text(size = text.font.size, color = "black"),
            strip.text = element_text(size = text.font.size, color = "black", face="bold"),
            legend.text = element_text(size = text.font.size, color = "black"),
            panel.grid.major = element_blank(), # add horizontal grid
            panel.grid.minor = element_blank(), # remove grid
            panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
            axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
            legend.position = "none")
    print(var.fig)
    save.fig.to.pptx(var.fig, fig5.ppt.path, T, T, img.width = 2.4, img.height = 2.4, F)
    panel.matches <- which(!is.na(panel.spec$Var) &
                           panel.spec$Var == as.character(test.var) &
                           panel.spec$GroupVariable == group.label &
                           panel.spec$Category == "Shared")
    for (panel.i in panel.matches) {
      published.panel.plots[[panel.spec$Panel[panel.i]]] <- var.fig
    }

  }
}

# 12. Export the published Figure 5 panels in manuscript order -----------------
# The deck contains component plots, not the final manually assembled figure.
save.fig.to.pptx(fig2, fig5.selected.ppt.path, F, T,
                 img.width = 7.2, img.height = 6, save.as.image.in.ppt)
panel.spec$Exported <- FALSE
for (panel.i in seq_len(nrow(panel.spec))) {
  panel.key <- panel.spec$Panel[panel.i]
  if (!is.null(published.panel.plots[[panel.key]])) {
    save.fig.to.pptx(published.panel.plots[[panel.key]], fig5.selected.ppt.path, T, T,
                     img.width = 2.4, img.height = 2.4, F)
    panel.spec$Exported[panel.i] <- TRUE
  }
}
if (!all(panel.spec$Exported)) {
  warning("Some published Figure 5 panels were not exported; see Figure_5_panel_map.csv.")
}

# 13. Export audit tables and software environment ----------------------------
# These are additional outputs only. They do not feed back into the analysis.
write.csv(FRIDs.adj.reg, file.path(output.folder, "regression_FRIDs.csv"), row.names = FALSE)
write.csv(Falls.adj.reg, file.path(output.folder, "regression_Falls.csv"), row.names = FALSE)
write.csv(features.bet.FRIDs, file.path(output.folder, "group_comparison_FRIDs.csv"), row.names = FALSE)
write.csv(features.bet.Falls, file.path(output.folder, "group_comparison_Falls.csv"), row.names = FALSE)
write.csv(features.bet.merge2, file.path(output.folder, "feature_overlap.csv"), row.names = FALSE)
write.csv(data.frame(Feature = names(features.df.clean)[-seq_len(8L)]),
          file.path(output.folder, "retained_features.csv"), row.names = FALSE)
write.csv(suppl.fig1.plot.data, file.path(output.folder, "Suppl_Figure_1_plot_data.csv"), row.names = FALSE)
write.csv(panel.spec, file.path(output.folder, "Figure_5_panel_map.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(output.folder, "session_info.txt"))
