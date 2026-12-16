# =============================================================================
# FRID exposure classification | Stage 2: Figure 4 and SHAP interpretation
# Load the saved fitted models and exact partition. No fitting or data splitting.
# Figure 4A: test-set confusion matrix; Figure 4B: SHAP beeswarm;
# Figure 4C: SHAP dependence plots. Additional explanation plots are optional.
# =============================================================================
Script.Name <- "AI_model_explanation_v1"

# 1. Configuration ------------------------------------------------------------
workspace.root <- 'D:/Workspace/local_dev/paper repositories/FRIDs-Game-Based-Assessment'
local.workspace <- file.path(workspace.root, "local_workspace")
func.scripts.path <- file.path(workspace.root, "scripts", "my_functional_scripts")
data.path <- file.path(workspace.root, "data")
model.folder <- file.path(workspace.root, "AI_models")
model.save.path <- file.path(model.folder, "selected_FRIDs_model.rds")
output.folder <- file.path(workspace.root, "outcomes", "AI_explain")
dir.create(output.folder, recursive = TRUE, showWarnings = FALSE)
output.ppt.path <- file.path(output.folder, "Figure_4.pptx")
extra.global.ppt.path <- file.path(output.folder, "SHAP_additional_global_plots.pptx")
local.ppt.path <- file.path(output.folder, "SHAP_additional_local_plots.pptx")
save.as.image.in.ppt <- FALSE
# Optional participant-level SHAP visualizations (disabled by default).
export.local.explanations <- FALSE
# Use the same fitted model for performance evaluation and SHAP by default.
figure4A.model <- "SHAP-refitted model"
# Rank and number features by mean absolute test-set SHAP values.
figure4.feature.order <- "mean_abs_shap"

# 2. Load libraries and helper scripts -----------------------------------------
source(file.path(func.scripts.path, "my_global_functions.R"))
source(file.path(func.scripts.path, "my_libraries.R"))
source(file.path(func.scripts.path, "R_intergroup_diff_test_functions.R"))
source(file.path(func.scripts.path, "iq_game_feature_extraction_v1.R"))
source(file.path(func.scripts.path, "my_ggplot_themes.R"))
source(file.path(func.scripts.path, "AI_model_training.R"))
source(file.path(func.scripts.path, "feature_selection_helper.R"))

library(caret)
library(fastshap)
library(shapviz)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(grid)   # unit()
text.font.size <- 8

# 3. Restore the exact fitted objects and analysis rows -------------------------
if (!file.exists(model.save.path)) stop("Run AI_model_training_v1.R first: ", model.save.path)
model.bundle <- readRDS(model.save.path)
stopifnot(identical(model.bundle$schema.version, 1L))
model.obj <- model.bundle$model.obj
rebuild.model <- model.bundle$rebuild.model
training.set <- model.bundle$training.set
testing.set <- model.bundle$testing.set
final.features <- model.bundle$final.features
selected.classifier <- model.bundle$selected.classifier
model.train.df <- subset(training.set, select = c("class", final.features))
training.set$class <- factor(training.set$class, levels = c("withFRIDs", "withoutFRIDs"))
testing.set$class  <- factor(testing.set$class,  levels = c("withFRIDs", "withoutFRIDs"))
stopifnot(length(final.features) > 0L,
          all(final.features %in% names(training.set)),
          all(final.features %in% names(testing.set)),
          !anyNA(testing.set$class),
          identical(model.bundle$positive.class, "withFRIDs"))
X_train <- training.set[, final.features, drop = FALSE]
X_test  <- testing.set[,  final.features, drop = FALSE]

pos_class <- "withFRIDs"

pred_wrapper <- function(object, newdata) {
  p <- predict(object, newdata = newdata, type = "prob")
  as.numeric(p[, pos_class])
}

# 4. Figure 4A: test-set performance -------------------------------------------
# Evaluate both saved fits using caret's class prediction method.
# The main panel uses the explanation model so its performance corresponds to
# the model explained in panels B/C. The CV-selected fit is exported separately.
evaluate.saved.model <- function(fit) {
  predicted <- factor(predict(fit, newdata = X_test), levels = levels(testing.set$class))
  stopifnot(!anyNA(predicted), length(predicted) == nrow(testing.set))
  cm <- caret::confusionMatrix(data = predicted, reference = testing.set$class,
                               positive = pos_class)
  list(predicted = predicted, cm = cm)
}
cv.eval <- evaluate.saved.model(model.obj)
refit.eval <- evaluate.saved.model(rebuild.model)
print(cv.eval$cm)
print(refit.eval$cm)
if (!identical(cv.eval$predicted, refit.eval$predicted)) {
  warning("CV-selected and SHAP-refitted models give different test predictions.")
}
performance.row <- function(evaluation, model.name) {
  data.frame(Model = model.name,
             Accuracy = unname(evaluation$cm$overall["Accuracy"]),
             Kappa = unname(evaluation$cm$overall["Kappa"]),
             Sensitivity = unname(evaluation$cm$byClass["Sensitivity"]),
             Specificity = unname(evaluation$cm$byClass["Specificity"]),
             BalancedAccuracy = unname(evaluation$cm$byClass["Balanced Accuracy"]))
}
performance.df <- rbind(performance.row(cv.eval, "CV-selected model"),
                        performance.row(refit.eval, "SHAP-refitted model"))
stopifnot(figure4A.model %in% performance.df$Model)
figure4A.eval <- if (figure4A.model == "CV-selected model") cv.eval else refit.eval
performance.df$UsedForFigure4A <- performance.df$Model == figure4A.model
write.csv(performance.df, file.path(output.folder, "Figure_4A_performance.csv"), row.names = FALSE)
write.csv(as.data.frame(cv.eval$cm$table), file.path(output.folder, "confusion_matrix_CV.csv"), row.names = FALSE)
write.csv(as.data.frame(refit.eval$cm$table), file.path(output.folder, "confusion_matrix_SHAP_model.csv"), row.names = FALSE)
cm.df <- as.data.frame(figure4A.eval$cm$table)
cm.df$Prediction <- factor(cm.df$Prediction, levels = c("withFRIDs", "withoutFRIDs"), labels = c("with FRIDs", "w/o FRIDs"))
cm.df$Reference <- factor(cm.df$Reference, levels = c("withoutFRIDs", "withFRIDs"), labels = c("w/o FRIDs", "with FRIDs"))
cm.df$Cell <- ifelse(as.character(cm.df$Prediction) != as.character(cm.df$Reference), "Error",
                     ifelse(cm.df$Prediction == "with FRIDs", "FRIDs", "No FRIDs"))
fig4A <- ggplot(cm.df, aes(x = Prediction, y = Reference, fill = Cell)) +
  geom_tile(color = "white", linewidth = 0.5) + geom_text(aes(label = Freq), size = 4) +
  scale_fill_manual(values = c(Error = "#EEEEEE", FRIDs = "#E8759A", `No FRIDs` = "#79A5DC")) +
  scale_x_discrete(position = "top") + coord_equal() +
  labs(title = paste0("Figure 4A: ", selected.classifier),
       subtitle = sprintf("Train: %d | Test: %d | Accuracy: %.0f%% | Cohen's kappa: %.2f",
                          nrow(training.set), nrow(testing.set),
                          100 * figure4A.eval$cm$overall["Accuracy"], figure4A.eval$cm$overall["Kappa"]),
       x = "Prediction", y = "Reference") +
  theme_minimal(base_size = text.font.size) +
  theme(legend.position = "none", panel.grid = element_blank(), axis.title = element_text(face = "bold"))
print(fig4A)
save.fig.to.pptx(ggfig = fig4A, path = output.ppt.path, append = FALSE, vertical = TRUE,
                 img.width = 5, img.height = 3, as.image = save.as.image.in.ppt)

# 5. Feature labels and SHAP computation ---------------------------------------
feature.info.df <- get.feature.full.info.V2(names(model.train.df[, -1]))

feature.info.df$LabelStr <- paste(
  feature.info.df$Name, " (",
  feature.info.df$Game, ", ",
  feature.info.df$Group, ", ",
  substr(feature.info.df$Unit, 2, nchar(feature.info.df$Unit)),
  sep = ""
)

feature.info.df$LabelStrWrapLength <- str_wrap(feature.info.df$LabelStr, 35)

label_map <- NULL
if (all(c("Label", "LabelStrWrapLength") %in% colnames(feature.info.df))) {
  label_map <- setNames(feature.info.df$LabelStrWrapLength, feature.info.df$Label)
} else if (all(c("Label", "LabelStr") %in% colnames(feature.info.df))) {
  label_map <- setNames(feature.info.df$LabelStr, feature.info.df$Label)
}
# Use named labels to prevent misalignment when shapviz sorts by importance.
full.label.map <- setNames(feature.info.df$LabelStr, feature.info.df$Label)
stopifnot(all(final.features %in% names(full.label.map)))
pred_wrapper(rebuild.model, X_test[1:3, , drop = FALSE])

set.seed(1)
bg_n <- min(30, nrow(X_train))
X_bg <- X_train[sample(seq_len(nrow(X_train)), bg_n), , drop = FALSE]

set.seed(1)
shap_test <- fastshap::explain(
  object       = rebuild.model,
  X            = X_bg,
  newdata      = X_test,
  pred_wrapper = pred_wrapper,
  nsim         = 300
)

sv_test <- shapviz(shap_test, X = X_test)
class(sv_test)

# Rank features by mean absolute SHAP on the saved test set.
importance <- sort(colMeans(abs(as.matrix(shap_test))), decreasing = TRUE)
stopifnot(!anyDuplicated(names(importance)), !anyDuplicated(feature.info.df$Label),
          setequal(names(importance), final.features),
          all(is.finite(importance)))

display.features <- names(importance)
feature.ranking <- data.frame(
  FeatureNo = paste0("F", seq_along(display.features)),
  Feature = display.features,
  Label = unname(full.label.map[display.features]),
  MeanAbsSHAP = unname(importance[display.features]),
  ImportanceRank = seq_along(display.features),
  stringsAsFactors = FALSE
)
stopifnot(!anyNA(feature.ranking$Label))
# Use the same feature IDs, labels and ordering for panels B and C.
feature.info.df$FeatureNo <- feature.ranking$FeatureNo[match(feature.info.df$Label, feature.ranking$Feature)]
rank.label.map <- setNames(paste0(feature.ranking$FeatureNo, ". ", feature.ranking$Label),
                           feature.ranking$Feature)
importance.ranking <- feature.ranking
print(feature.ranking)

# 6. Figure 4B: SHAP beeswarm --------------------------------------------------
p1 <- shapviz::sv_importance(sv_test, kind = "beeswarm") +
  scale_y_discrete(limits = rev(display.features), labels = rank.label.map) +
  scale_color_gradientn(
    colours = c("#1E88E5", "#FF0D57"),
    name = "Feature value",
    breaks = c(0, 1),
    labels = c("Low", "High"),
    guide = guide_colorbar(
      barheight = unit(70, "mm"),
      barwidth  = unit(4, "mm"),
      ticks = FALSE,
      title.position = "right"
    )
  ) +
  theme(
    legend.position = "right",
    text = element_text(size = text.font.size, family = "sans", color = "black"),
    plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
    axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
    axis.text = element_text(size = text.font.size, color = "black"),
    strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
    legend.text = element_text(size = text.font.size, color = "black"),
    panel.grid.major = element_line(colour = "#efefefef"),
    panel.grid.minor = element_line(colour = "#efefefef"),
    panel.background = element_rect(fill = "white"),
    axis.line = element_line(colour = "black"),
    legend.title = element_text(angle = 90, vjust = 10, hjust = 0.5)
  )

if (length(p1$layers) >= 2L) {
  p1$layers[[2]]$aes_params$size  <- 1.2
  p1$layers[[2]]$aes_params$alpha <- 0.75
} else {
  warning("Unexpected shapviz beeswarm layer structure; check point styling.")
}

print(p1)
save.fig.to.pptx(ggfig = p1, path = output.ppt.path, append = T, vertical = T, img.width = 7, img.height = 2.4, as.image = save.as.image.in.ppt)

# 7. Figure 4C: SHAP dependence plots -----------------------------------------
for (n.feature in seq_len(nrow(feature.ranking))) {
  
  feature.name <- feature.ranking$Feature[n.feature]
  
  feature.descrption <- feature.ranking$Label[n.feature]
  
  p3 <- shapviz::sv_dependence(sv_test, v = feature.name) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    aes(color = NULL) +
    xlab(label = feature.descrption) +
    labs(tag = feature.ranking$FeatureNo[n.feature]) +
    theme(
      legend.position = "none",
      text = element_text(size = text.font.size, family = "sans", color = "black"),
      plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
      axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
      axis.text = element_text(size = text.font.size, color = "black"),
      strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
      legend.text = element_text(size = text.font.size, color = "black"),
      panel.grid.major = element_line(colour = "#efefefef"),
      panel.grid.minor = element_line(colour = "#efefefef"),
      panel.background = element_rect(fill = "white"),
      axis.line = element_line(colour = "black")
    )
  
  p3$layers[[1]]$aes_params$size   <- 1.2
  p3$layers[[1]]$aes_params$alpha  <- 0.75
  p3$layers[[1]]$aes_params$colour <- "#1E88E5"
  
  print(p3)
  
  save.fig.to.pptx(ggfig = p3, path = output.ppt.path, append = T, vertical = T, img.width = 2.4, img.height = 1.8, as.image = save.as.image.in.ppt)
  
}

# 8. Additional global SHAP plots ---------------------------------------------
p1.small <- p1 + scale_y_discrete(limits = rev(display.features),
                                  labels = setNames(feature.info.df$Label, feature.info.df$Label))
print(p1.small)
save.fig.to.pptx(ggfig = p1.small, path = extra.global.ppt.path, append = F, vertical = T, img.width = 7, img.height = 2.4, as.image = save.as.image.in.ppt)
save.fig.to.pptx(ggfig = p1.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 6, img.height = 2.4, as.image = save.as.image.in.ppt)
save.fig.to.pptx(ggfig = p1.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 5, img.height = 2.4, as.image = save.as.image.in.ppt)
save.fig.to.pptx(ggfig = p1.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 4.5, img.height = 2.4, as.image = save.as.image.in.ppt)
save.fig.to.pptx(ggfig = p1.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 4, img.height = 2.4, as.image = save.as.image.in.ppt)
p2 <- shapviz::sv_importance(sv_test, kind = "bar") +
  scale_y_discrete(limits = rev(display.features), labels = rank.label.map)
print(p2)
save.fig.to.pptx(ggfig = p2, path = extra.global.ppt.path, append = T, vertical = T, img.width = 7, img.height = 2.4, as.image = save.as.image.in.ppt)
p2.small <- shapviz::sv_importance(sv_test, kind = "bar") +
  scale_y_discrete(limits = rev(display.features), labels = setNames(feature.info.df$Is.Game.Feature, feature.info.df$Label))
print(p2.small)
save.fig.to.pptx(ggfig = p2.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 3, img.height = 2.4, as.image = save.as.image.in.ppt)
save.fig.to.pptx(ggfig = p2.small, path = extra.global.ppt.path, append = T, vertical = T, img.width = 2.4, img.height = 2.4, as.image = save.as.image.in.ppt)

# 9. Save SHAP and prediction results (restricted participant-level data) --------
pred_test <- pred_wrapper(rebuild.model, X_test)
baseline <- mean(pred_wrapper(rebuild.model, X_bg))
write.csv(feature.ranking, file.path(output.folder, "Figure_4_feature_ranking.csv"), row.names = FALSE)
write.csv(importance.ranking, file.path(output.folder, "Figure_4_SHAP_importance_ranking.csv"), row.names = FALSE)
write.csv(data.frame(Reference = testing.set$class, CVPrediction = cv.eval$predicted,
                     SHAPModelPrediction = refit.eval$predicted, PwithFRIDs = pred_test),
          file.path(output.folder, "test_predictions.csv"), row.names = FALSE)
saveRDS(list(shap_test = shap_test, X_test = X_test, X_bg = X_bg,
             baseline = baseline, pred_test = pred_test, feature.ranking = feature.ranking,
             importance.ranking = importance.ranking, display.order = figure4.feature.order),
        file.path(output.folder, "SHAP_results.rds"))
writeLines(capture.output(sessionInfo()), file.path(output.folder, "session_info.txt"))

# 10. Optional local SHAP explanations ----------------------------------------
# Exploratory participant-level visualizations.
if (export.local.explanations) {
  pred_test <- pred_wrapper(rebuild.model, X_test)
  
  baseline <- mean(pred_wrapper(rebuild.model, X_bg))
  
  sv_test_b <- shapviz(shap_test, X = X_test, baseline = baseline)
  
  check <- baseline + rowSums(shap_test)
  head(cbind(pred_test, check))
  
  idx_low  <- which.min(pred_test)
  idx_high <- which.max(pred_test)
  
  idx_low;  testing.set$class[idx_low]
  idx_high; testing.set$class[idx_high]
  
  p_A_low_with <- sv_waterfall(sv_test_b, row_id = idx_low, max_display = length(final.features)) +
    labs(title = paste0("A. Low-risk → withFRIDs, pred=", round(pred_test[idx_low], 3))) +
    scale_color_manual(values = c("#FF0D57", "#1E88E5")) +
    scale_fill_manual(values  = c("#FF0D57", "#1E88E5")) +
    theme(
      plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
      axis.text = element_text(size = text.font.size, color = "black"),
      axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
      strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
      legend.text = element_text(size = text.font.size, color = "black"),
      text = element_text(size = text.font.size, family = "sans", color = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      axis.line = element_line(colour = "black"),
      legend.position = "none"
    )
  
  p_D_high_with <- sv_waterfall(sv_test_b, row_id = idx_high, max_display = length(final.features)) +
    labs(title = paste0("D. High-risk → withFRIDs, pred=", round(pred_test[idx_high], 3))) +
    scale_color_manual(values = c("#FF0D57", "#1E88E5")) +
    scale_fill_manual(values  = c("#FF0D57", "#1E88E5")) +
    theme(
      plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
      axis.text = element_text(size = text.font.size, color = "black"),
      axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
      strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
      legend.text = element_text(size = text.font.size, color = "black"),
      text = element_text(size = text.font.size, family = "sans", color = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      axis.line = element_line(colour = "black"),
      legend.position = "none"
    )
  
  shap_test_wo <- -shap_test
  baseline_wo  <- 1 - baseline
  sv_test_b_wo <- shapviz(shap_test_wo, X = X_test, baseline = baseline_wo)
  pred_test_wo <- 1 - pred_test
  
  p_B_low_without <- sv_waterfall(sv_test_b_wo, row_id = idx_low, max_display = length(final.features)) +
    labs(title = paste0("B. Low-risk → withoutFRIDs, pred=", round(pred_test_wo[idx_low], 3))) +
    scale_color_manual(values = c("#FF0D57", "#1E88E5")) +
    scale_fill_manual(values  = c("#FF0D57", "#1E88E5")) +
    theme(
      plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
      axis.text = element_text(size = text.font.size, color = "black"),
      axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
      strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
      legend.text = element_text(size = text.font.size, color = "black"),
      text = element_text(size = text.font.size, family = "sans", color = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      axis.line = element_line(colour = "black"),
      legend.position = "none"
    )
  
  p_E_high_without <- sv_waterfall(sv_test_b_wo, row_id = idx_high, max_display = length(final.features)) +
    labs(title = paste0("E. High-risk → withoutFRIDs, pred=", round(pred_test_wo[idx_high], 3))) +
    scale_color_manual(values = c("#FF0D57", "#1E88E5")) +
    scale_fill_manual(values  = c("#FF0D57", "#1E88E5")) +
    theme(
      plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
      axis.text = element_text(size = text.font.size, color = "black"),
      axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
      strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
      legend.text = element_text(size = text.font.size, color = "black"),
      text = element_text(size = text.font.size, family = "sans", color = "black"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      axis.line = element_line(colour = "black"),
      legend.position = "none"
    )
  
  p_A_low_with
  p_B_low_without
  p_D_high_with
  p_E_high_without
  
  p_A_low_with2 <- p_A_low_with +   scale_y_discrete(labels = full.label.map)
  p_B_low_without2 <- p_B_low_without +   scale_y_discrete(labels = full.label.map)
  p_D_high_withh2 <- p_D_high_with +   scale_y_discrete(labels = full.label.map)
  p_E_high_without2 <- p_E_high_without +   scale_y_discrete(labels = full.label.map)
  
  save.fig.to.pptx(ggfig = p_A_low_with, path = local.ppt.path, append = F, vertical = T, img.width = 7, img.height = 7, as.image = save.as.image.in.ppt)
  save.fig.to.pptx(ggfig = p_A_low_with2, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 3.2, as.image = save.as.image.in.ppt)
  
  save.fig.to.pptx(ggfig = p_B_low_without, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 7, as.image = save.as.image.in.ppt)
  save.fig.to.pptx(ggfig = p_B_low_without2, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 3.2, as.image = save.as.image.in.ppt)
  
  save.fig.to.pptx(ggfig = p_D_high_with, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 7, as.image = save.as.image.in.ppt)
  save.fig.to.pptx(ggfig = p_D_high_withh2, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 3.2, as.image = save.as.image.in.ppt)
  
  save.fig.to.pptx(ggfig = p_E_high_without, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 7, as.image = save.as.image.in.ppt)
  save.fig.to.pptx(ggfig = p_E_high_without2, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 3.2, as.image = save.as.image.in.ppt)
  
  build_sample_vs_group_df_test <- function(shap_mat, class_vec, feature_names, sample_row_id, group_name) {
    shap_mat <- as.matrix(shap_mat)
    idx_grp <- which(class_vec == group_name)
    if (length(idx_grp) == 0) stop(paste0("No TEST rows in group: ", group_name))
    
    tibble(
      feature = feature_names,
      sample  = as.numeric(shap_mat[sample_row_id, feature_names]),
      mean    = as.numeric(colMeans(shap_mat[idx_grp, feature_names, drop = FALSE], na.rm = TRUE))
    )
  }
  
  plot_sample_vs_group_bar <- function(df_wide,
                                       title = "",
                                       col_sample = "#1E88E5",
                                       col_mean   = "#FF0D57",
                                       legend_sample = "Sample",
                                       legend_mean   = "Group mean",
                                       label_map = NULL,
                                       stacked = FALSE,
                                       rotate_deg = 60) {
    
    df <- df_wide |>
      pivot_longer(cols = c(sample, mean),
                   names_to = "type_raw", values_to = "shap") |>
      mutate(
        type = factor(type_raw, levels = c("sample", "mean"))
      )
    
    x_labels <- df_wide$feature
    if (!is.null(label_map)) {
      x_labels <- ifelse(df_wide$feature %in% names(label_map),
                         label_map[df_wide$feature],
                         df_wide$feature)
    }
    names(x_labels) <- df_wide$feature
    
    pos <- if (stacked) "stack" else position_dodge(width = 0.75)
    
    ggplot(df, aes(x = feature, y = shap, fill = type)) +
      geom_col(position = pos, width = 0.65) +
      geom_hline(yintercept = 0, linewidth = 0.6) +
      scale_x_discrete(labels = x_labels) +
      scale_fill_manual(
        values = c(sample = col_sample, mean = col_mean),
        breaks = c("sample", "mean"),
        labels = c(legend_sample, legend_mean)
      ) +
      labs(title = title, x = NULL, y = "SHAP value") +
      theme_bw() +
      theme(
        text = element_text(size = text.font.size, family = "sans", color = "black"),
        plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
        axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
        axis.text  = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(angle = rotate_deg, hjust = 1, vjust = 1),
        legend.title = element_blank()
      )
  }
  
  features_11 <- final.features
  stopifnot(all(features_11 %in% colnames(as.matrix(shap_test))))
  
  df_C <- build_sample_vs_group_df_test(
    shap_mat      = shap_test,
    class_vec     = testing.set$class,
    feature_names = features_11,
    sample_row_id = idx_low,
    group_name    = "withFRIDs"
  )
  
  p_4C_like <- plot_sample_vs_group_bar(
    df_wide       = df_C,
    title         = paste0("Test set: Low predicted FRID probability, row ", idx_low, " vs mean(withFRIDs)"),
    col_sample    = "#1E88E5",
    col_mean      = "#FF0D57",
    legend_sample = "Low-risk sample",
    legend_mean   = "Mean SHAP (withFRIDs)",
    label_map     = label_map,
    stacked       = FALSE,
    rotate_deg    = 90
  )
  
  df_F <- build_sample_vs_group_df_test(
    shap_mat      = shap_test,
    class_vec     = testing.set$class,
    feature_names = features_11,
    sample_row_id = idx_high,
    group_name    = "withoutFRIDs"
  )
  
  p_4F_like <- plot_sample_vs_group_bar(
    df_wide       = df_F,
    title         = paste0("Test set: High predicted FRID probability, row ", idx_high, " vs mean(withoutFRIDs)"),
    col_sample    = "#FF0D57",
    col_mean      = "#1E88E5",
    legend_sample = "High-risk sample",
    legend_mean   = "Mean SHAP (withoutFRIDs)",
    label_map     = label_map,
    stacked       = FALSE,
    rotate_deg    = 90
  )
  
  p_4C_like
  p_4F_like
  
  save.fig.to.pptx(ggfig = p_4C_like, path = local.ppt.path, append = T, vertical = T, img.width = 4.8, img.height = 3.2, as.image = save.as.image.in.ppt)
  save.fig.to.pptx(ggfig = p_4F_like, path = local.ppt.path, append = T, vertical = T, img.width = 4.8, img.height = 3.2, as.image = save.as.image.in.ppt)
  
  ord <- order(pred_test, decreasing = TRUE)
  
  if (exists("sv_force", where = asNamespace("shapviz"), inherits = FALSE)) {
    p_force <- shapviz::sv_force(sv_test_b, row_id = ord, max_display = 10) +
      labs(title = "sv_force (aggregated in this shapviz version)") +
      theme_bw()
    p_force
  } else {
    print(grep("force", ls("package:shapviz"), value = TRUE))
  }
  
  plot_force_like <- function(shap_mat, pred, baseline, order_idx,
                              top_k = 10, include_other = TRUE) {
    
    shap_o <- as.matrix(shap_mat)[order_idx, , drop = FALSE]
    n <- nrow(shap_o)
    
    imp <- colMeans(abs(shap_o), na.rm = TRUE)
    top_feats <- names(sort(imp, decreasing = TRUE))[seq_len(min(top_k, length(imp)))]
    
    if (include_other && length(top_feats) < ncol(shap_o)) {
      other <- rowSums(shap_o[, setdiff(colnames(shap_o), top_feats), drop = FALSE])
      shap_s <- cbind(shap_o[, top_feats, drop = FALSE], Other = other)
      feat_order <- c(top_feats, "Other")
    } else {
      shap_s <- shap_o[, top_feats, drop = FALSE]
      feat_order <- top_feats
    }
    
    rects <- list()
    
    for (i in seq_len(n)) {
      vals <- shap_s[i, feat_order]
      pos  <- pmax(vals, 0)
      neg  <- pmin(vals, 0)
      
      pos_cum <- c(0, cumsum(pos))
      for (j in seq_along(feat_order)) {
        if (pos[j] == 0) next
        rects[[length(rects) + 1]] <- data.frame(
          sample = i,
          feature = feat_order[j],
          value = pos[j],
          sign = "pos",
          xmin = i - 0.5, xmax = i + 0.5,
          ymin = baseline + pos_cum[j],
          ymax = baseline + pos_cum[j + 1]
        )
      }
      
      neg_cum <- c(0, cumsum(neg))
      for (j in seq_along(feat_order)) {
        if (neg[j] == 0) next
        rects[[length(rects) + 1]] <- data.frame(
          sample = i,
          feature = feat_order[j],
          value = neg[j],
          sign = "neg",
          xmin = i - 0.5, xmax = i + 0.5,
          ymin = baseline + neg_cum[j + 1],
          ymax = baseline + neg_cum[j],
          stringsAsFactors = FALSE
        )
      }
    }
    
    df <- bind_rows(rects)
    
    pred_from_shap <- baseline + rowSums(shap_s)
    df_line <- data.frame(sample = seq_len(n), pred = pred_from_shap)
    
    ggplot(df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)) +
      geom_rect(aes(fill = sign, alpha = abs(value)), color = NA) +
      geom_hline(yintercept = baseline, linetype = "dashed") +
      geom_line(data = df_line, aes(x = sample, y = pred),
                inherit.aes = FALSE, linewidth = 0.4) +
      scale_fill_manual(values = c(pos = "#FF0D57", neg = "#1E88E5")) +
      scale_alpha(range = c(0.15, 0.95), guide = "none") +
      labs(
        x = "Samples ordered by predicted risk",
        y = "Model output (baseline ± contributions)",
        title = "Force-like plot (TEST set ordered by predicted risk)"
      ) +
      theme_bw() +
      theme(
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        text = element_text(size = text.font.size, family = "sans", color = "black"),
        plot.title = element_text(size = text.font.size * 1.2, face = "bold"),
        axis.title = element_text(size = text.font.size, color = "black", face = "bold"),
        axis.text = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face = "bold"),
        legend.text = element_text(size = text.font.size, color = "black")
      )
  }
  
  p_g <- plot_force_like(
    shap_mat      = shap_test,
    pred          = pred_test,
    baseline      = baseline,
    order_idx     = ord,
    top_k         = 10,
    include_other = TRUE
  )
  p_g
  save.fig.to.pptx(ggfig = p_g, path = local.ppt.path, append = T, vertical = T, img.width = 7, img.height = 2.4, as.image = save.as.image.in.ppt)
}
