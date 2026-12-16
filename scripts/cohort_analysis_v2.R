# =============================================================================
# Cohort analysis | FRIDs and game-based functional assessment
# Purpose: Generate the cohort summary and medication / functional-score plots
#          (Table 1 and Figures 2–3 in the original analysis script).
# Usage:   Set workspace.root if needed, then run this script in R.
# Inputs:  cohort_characteristics.rds, medication_records_STOPPFALL.rds,
#          and Radar_sit_scores.csv (all in data/).
# Note:    Do not commit restricted inputs, participant-level outputs or logs.
# =============================================================================

Script.Name<-c("cohort_analysis_v2")

# 1. Configuration ------------------------------------------------------------
workspace.root <- 'D:/Workspace/local_dev/paper repositories/FRIDs-Game-Based-Assessment'
local.workspace <- paste(workspace.root, "local_workspace", sep = "/")
func.scripts.path <- paste(workspace.root, "scripts", "my_functional_scripts", sep = "/")
data.path <- paste(workspace.root, "data", sep = "/")

# Output directory (may contain participant-level information)
output.folder <- paste(workspace.root, "outcomes", sep = "/")
if (!dir.exists(output.folder)){
  dir.create(output.folder, showWarnings = T)
}
save.as.image.in.ppt <- F

# 2. Load helper scripts ------------------------------------------------------
source(paste(func.scripts.path, "my_global_functions.R", sep = "/"))
source(paste(func.scripts.path, "my_libraries.R", sep = "/"))
source(paste(func.scripts.path, "R_intergroup_diff_test_functions.R", sep = "/"))
source(paste(func.scripts.path, "iq_game_feature_extraction_v1.R", sep = "/"))
source(paste(func.scripts.path, "my_ggplot_themes.R", sep = "/"))

# 3. Load analysis-ready cohort and medication data ----------------------------
# Clinical variables have already been filtered and recoded. Medication records
# have already been reshaped and joined to their ATC and STOPPFALL labels.
# RDS preserves the original factor levels and data types used in the analysis.
pat.df <- readRDS(file.path(data.path, "cohort_characteristics.rds"))
med.names.df1.melt3 <- readRDS(
  file.path(data.path, "medication_records_STOPPFALL.rds")
)

# 4. STOPPFALL medication counts and participant exposure groups --------------
# Count distinct medication names and FRIDs per participant.
pats.med.df1 <- data.frame()
pats.med.freq.df1 <- data.frame()
for(pat.id in unique(med.names.df1.melt3$PatientId)){
  per.pat.med.df <- subset(med.names.df1.melt3, PatientId==pat.id)
  per.pat.FRIDs <- unique(per.pat.med.df[per.pat.med.df$IsFRID=="Yes", "Med.Name"])
  per.pat.med.df$number.of.Meds <- length(unique(per.pat.med.df$Med.Name))
  per.pat.med.df$number.of.FRIDs <- length(per.pat.FRIDs)
  pats.med.df1 <- rbind(pats.med.df1, per.pat.med.df)

  pats.med.freq.df1 <- rbind(pats.med.freq.df1, data.frame(PatientId=pat.id, number.of.Meds=length(unique(per.pat.med.df$Med.Name)), number.of.FRIDs=length(per.pat.FRIDs)))
}
pats.med.freq.df1 <- pats.med.freq.df1[order(pats.med.freq.df1$number.of.FRIDs, pats.med.freq.df1$number.of.Meds, decreasing = T), ]
pats.med.freq.df1$PatFRIDsGroup <- "w/o FRIDs"
pats.med.freq.df1[pats.med.freq.df1$number.of.FRIDs!=0, "PatFRIDsGroup"] <- "with FRIDs"
pats.med.freq.df1$PatFRIDsGroup <- factor(pats.med.freq.df1$PatFRIDsGroup, levels = c("w/o FRIDs", "with FRIDs"))
table(pats.med.freq.df1$PatFRIDsGroup)

# Assign participant exposure groups to the medication-level table.
pats.med.df1$PatFRIDsGroup <- "w/o FRIDs"
pats.med.df1[pats.med.df1$number.of.FRIDs!=0, "PatFRIDsGroup"] <- "with FRIDs"
pats.med.df1$PatFRIDsGroup <- factor(pats.med.df1$PatFRIDsGroup, levels = c("w/o FRIDs", "with FRIDs"))
pats.med.df1 <- pats.med.df1[order(pats.med.df1$PatFRIDsGroup, pats.med.df1$number.of.FRIDs, pats.med.df1$number.of.Meds, decreasing = T), ]
table(pats.med.df1$PatFRIDsGroup)

# 5. Figure 2A: Participant medication use by FRID exposure -------------------
fig2.ppt.path <- paste(output.folder, paste("fig2_", Sys.Date(), ".pptx"), sep = "/")

figure1.df <- pats.med.df1
figure1.df$PatientId <- factor(figure1.df$PatientId, levels = pats.med.freq.df1$PatientId)
figure1.df$PatientNo <- as.numeric(figure1.df$PatientId)
figure1.df$Med.C.No <- as.numeric(substr(figure1.df$Med, 4, 6))

rect.width <- 0.45
rect.height <- 0.4
text.font.size <- 8
meds.fig1 <- ggplot(data = figure1.df)+
  geom_rect(aes(xmin = PatientNo-rect.width, xmax = PatientNo+rect.width, ymin = Med.C.No-rect.height, ymax = Med.C.No+rect.height, fill = IsFRID))+
  facet_wrap(.~PatFRIDsGroup, ncol = 1, scales = "free")+
  scale_fill_manual(values = c("#00BFC4", "#F8766D" ))+
  scale_x_continuous(breaks = unique(figure1.df$PatientNo), labels = unique(figure1.df$PatientId))+
  scale_y_continuous(breaks = unique(figure1.df$Med.C.No), labels = unique(figure1.df$Med.C.No))+
  labs(title = "Patient medication usage by FRID groups", fill="Is FRIDs?", x="Patient ID", y="No. of medications")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text.x = element_text(size = text.font.size, color = "black", angle = 60, vjust = 1, hjust = 1),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(color = "#dddddd"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "top")
print(meds.fig1)
save.fig.to.pptx(ggfig = meds.fig1, path=fig2.ppt.path, append=F,  vertical = F, img.width = 10.5, img.height = 6, as.image=save.as.image.in.ppt)

# Medication-use plot with ATC class labels.
meds.fig2 <- ggplot(data = figure1.df)+
  geom_rect(aes(xmin = PatientNo-rect.width, xmax = PatientNo+rect.width, ymin = Med.C.No-rect.height, ymax = Med.C.No+rect.height, fill = IsFRID))+
  geom_text(aes(x=PatientNo, y=Med.C.No, label = ATC.Class), color="black", size = text.font.size/.pt*0.6)+
  facet_wrap(.~PatFRIDsGroup, ncol = 1, scales = "free")+
  scale_fill_manual(values = c("#00BFC4", "#F8766D" ))+
  scale_x_continuous(breaks = unique(figure1.df$PatientNo), labels = unique(figure1.df$PatientId))+
  scale_y_continuous(breaks = unique(figure1.df$Med.C.No), labels = unique(figure1.df$Med.C.No))+
  labs(title = "Patient medication usage by FRID groups", fill="Is FRIDs?", x="Patient ID", y="No. of medications")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text.x = element_text(size = text.font.size, color = "black", angle = 60, vjust = 1, hjust = 1),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(color = "#dddddd"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "top")
print(meds.fig2)
save.fig.to.pptx(ggfig = meds.fig2, path=fig2.ppt.path, append=T,  vertical = F, img.width = 10.5, img.height = 6, as.image=save.as.image.in.ppt)

# 6. Figure 2B: Medication frequencies by ATC class ---------------------------
FRID.Meds.df <- subset(figure1.df, IsFRID=="Yes")

FRID.Meds.freq.df <- as.data.frame(table(FRID.Meds.df$ATC.Class))
names(FRID.Meds.freq.df) <- c("ATC.Class", "Pats.Count")
FRID.Meds.freq.df <- FRID.Meds.freq.df[order(FRID.Meds.freq.df$Pats.Count, decreasing = T), ]
ATC.Class.Order <- FRID.Meds.freq.df$ATC.Class

Meds.freq.df <- as.data.frame(table(FRID.Meds.df$ATC.Class, FRID.Meds.df$Med.Name))
names(Meds.freq.df) <- c("ATC.Class", "Med.Name", "Pats.Count")
Meds.freq.df <- subset(Meds.freq.df, Pats.Count>0)
Meds.freq.df <- Meds.freq.df[order(Meds.freq.df$Pats.Count, decreasing = T), ]
Meds.freq.df$Med.Name <- factor(Meds.freq.df$Med.Name, levels = Meds.freq.df$Med.Name)
Meds.freq.df$ATC.Class <- factor(Meds.freq.df$ATC.Class, levels = ATC.Class.Order, labels = paste(FRID.Meds.freq.df$ATC.Class, "/n(n=", FRID.Meds.freq.df$Pats.Count, ")", sep = ""))
table(Meds.freq.df$ATC.Class )

figure2.df <- Meds.freq.df

fig2.hori <- ggplot(data = figure2.df, aes(x=Med.Name, y=Pats.Count))+
  geom_bar(stat = "identity", fill="#F8766Dc0")+
  facet_grid(.~ATC.Class, scales = "free_x", space = "free_x")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text.x = element_text(size = text.font.size, color = "black", angle = 60, vjust = 1, hjust = 1),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(color = "#dddddd"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "right")
fig2.hori
save.fig.to.pptx(ggfig = fig2.hori, path=fig2.ppt.path, append=T,  vertical = F, img.width = 10.5, img.height = 4, as.image=save.as.image.in.ppt)

figure2.df$Med.Name <- factor(figure2.df$Med.Name, levels = rev(Meds.freq.df$Med.Name))
fig2.vert <- ggplot(data = figure2.df, aes(y=Med.Name, x=Pats.Count))+
  geom_bar(stat = "identity", fill="#F8766Dc0")+
  facet_grid(ATC.Class~., scales = "free_y", space = "free_y", switch = "y")+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_line(color = "#dddddd"), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_blank(), # remove background
        axis.line = element_line(colour = "black"), # draw axis line in black
        legend.position = "right",
        strip.placement = "outside",     # Place strips outside the plot area
        strip.text.y.left = element_text(angle = 90)  # Optional: makes left strip text horizontal
  )
fig2.vert
save.fig.to.pptx(ggfig = fig2.vert, path=fig2.ppt.path, append=T,  vertical = F, img.width = 4, img.height = 7.5, as.image=save.as.image.in.ppt)

# 7. Table 1: Cohort characteristics ------------------------------------------

pat.df <- merge(pats.med.freq.df1[, c("PatientId", "PatFRIDsGroup")], pat.df, by="PatientId", all = "T")

overall.summary <- build.df.summary(target.df = pat.df, skip.column.names = c("PatientId", "PatFRIDsGroup", "PatientSource", "GameSessionDate"), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)
bet.PatFRIDsGroup.summary <- build.df.summary(target.df = pat.df, group.label.name = "PatFRIDsGroup",  skip.column.names = c("PatientId", "PatientSource", "GameSessionDate"), effective.digits = 1, debug.activated = T, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)
full.summary <- cbind(overall.summary, bet.PatFRIDsGroup.summary)

write.xlsx(full.summary, file = paste(output.folder, "table 1.xlsx", sep = "/"),
           sheetName = "Full", append = F, row.names = FALSE)
write.xlsx(overall.summary, file = paste(output.folder, "table 1.xlsx", sep = "/"),
           sheetName = "Overall", append = T, row.names = FALSE)
write.xlsx(bet.PatFRIDsGroup.summary, file = paste(output.folder, "table 1.xlsx", sep = "/"),
           sheetName = "Bet. Group", append = T, row.names = FALSE)

# 8. Figure 3: Game-based functional scores by exposure group ------------------
fig3.ppt.path <- paste(output.folder, paste("fig3_", Sys.Date(), ".pptx"), sep = "/")

game.features.save.folder <- paste(workspace.root, "data", sep = "/")
radar.sit.df <- read.csv(paste(game.features.save.folder, "Radar_sit_scores.csv",  sep = "/"), header = T)
names(radar.sit.df)[1] <- "PatientId"

# Derive participant-level ATC class exposure indicators.
med.df <- data.frame()
for (pat.id in unique(pats.med.df1$PatientId)) {
  per.pat.med.df1 <- subset(pats.med.df1, PatientId==pat.id)
  number.of.C03.meds <- nrow(subset(per.pat.med.df1, ATC.Class=="C03"))
  number.of.G04.meds <- nrow(subset(per.pat.med.df1, ATC.Class=="G04"))
  number.of.N06.meds <- nrow(subset(per.pat.med.df1, ATC.Class=="N06"))
  number.of.N02.meds <- nrow(subset(per.pat.med.df1, ATC.Class=="N02"))
  number.of.N05.N03.meds <- nrow(subset(per.pat.med.df1, ATC.Class=="N05"|ATC.Class=="N03"))
  med.df.row <- data.frame(PatientId=pat.id, PatFRIDsGroup=per.pat.med.df1$PatFRIDsGroup[1], C03=number.of.C03.meds>0, G04=number.of.G04.meds>0,
                           N06=number.of.N06.meds>0, N02=number.of.N02.meds>0, N05or03=number.of.N05.N03.meds>0)
  med.df <- rbind(med.df, med.df.row)
}
med.df$C03 <- factor(med.df$C03, levels = c(F, T), labels = c("w/o C03", "with C03"))
med.df$G04 <- factor(med.df$G04, levels = c(F, T), labels = c("w/o G04", "with G04"))
med.df$N06 <- factor(med.df$N06, levels = c(F, T), labels = c("w/o N06", "with N06"))
med.df$N02 <- factor(med.df$N02, levels = c(F, T), labels = c("w/o N02", "with N02"))
med.df$N05or03 <- factor(med.df$N05or03, levels = c(F, T), labels = c("w/o N05/03", "with N05/03"))

pat.subdf <- subset(pat.df, select=c("PatientId", "PatFRIDsGroup", "Falls", "Sex", "Age", "BMI", "DiabetesType", "DiabetesDuration"))
med.subdf <- subset(med.df, select=c("PatientId", "C03", "G04", "N06", "N02", "N05or03"))
merged.radar.df <- merge(pat.subdf,  med.subdf, by="PatientId", all=F)

openxlsx::write.xlsx(
  list(
    "pat list" = pat.df,
    "brief list" = merge(
      pat.subdf, med.subdf,
      by = "PatientId",
      all = F
    )
  ),
  file = file.path(output.folder, "cohort.xlsx"),
  overwrite = TRUE,
  rowNames = FALSE
)


merged.radar.df <- merge(merged.radar.df,  radar.sit.df, by="PatientId", all=F)

table(med.df$C03)
table(med.df$N02)
table(med.df$N05or03)

# Compare functional scores using the original summary settings.
test.vars <- names(radar.sit.df)[-c(1:7)]

group.label.var <- "PatFRIDsGroup"
radar.bet.FRIDs.summary <- build.df.summary(target.df = merged.radar.df, group.label.name = group.label.var, skip.column.names = setdiff(names(merged.radar.df), c(group.label.var, test.vars)), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)

group.label.var <- "C03"
radar.bet.C03.summary <- build.df.summary(target.df = merged.radar.df, group.label.name = group.label.var, skip.column.names = setdiff(names(merged.radar.df), c(group.label.var, test.vars)), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)

group.label.var <- "N02"
radar.bet.N02.summary <- build.df.summary(target.df = merged.radar.df, group.label.name = group.label.var, skip.column.names = setdiff(names(merged.radar.df), c(group.label.var, test.vars)), effective.digits = 1, debug.activated = F, only.mean.sd = T, group.test.enabled=T, detect.chisq.test.inaccuracy=F)

write.xlsx(merged.radar.df, file = paste(output.folder, "fig3 radar scores between FRIDs groups.xlsx", sep = "/"),
           sheetName = "List", append = F, row.names = FALSE)
write.xlsx(radar.bet.FRIDs.summary, file = paste(output.folder, "fig3 radar scores between FRIDs groups.xlsx", sep = "/"),
           sheetName = "FRIDs", append = T, row.names = FALSE)
write.xlsx(radar.bet.C03.summary, file = paste(output.folder, "fig3 radar scores between FRIDs groups.xlsx", sep = "/"),
           sheetName = "C03", append = T, row.names = FALSE)
write.xlsx(radar.bet.N02.summary, file = paste(output.folder, "fig3 radar scores between FRIDs groups.xlsx", sep = "/"),
           sheetName = "N02", append = T, row.names = FALSE)

# 8.1. Compare functional scores by overall FRID exposure.
compare.radar.df1 <- subset(merged.radar.df, select=c("PatientId", "PatFRIDsGroup",  "Skill", "Reaction", "Sensation", "Strength", "Endurance", "Balance"))
compare.radar.df1.melt <- reshape2::melt(compare.radar.df1, id.vars = c("PatientId", "PatFRIDsGroup"), variable.name = "Score", value.name = "Value")
PatFRIDsGroup.fill.colors <- c("#00BFC4", "#F8766D")

PatFRIDsGroup.radar.fig <- ggplot(data = compare.radar.df1.melt, aes(x=PatFRIDsGroup, y=Value, fill=PatFRIDsGroup))+
  geom_half_violin(side = "r", color=NA, alpha=0.35) +
  geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
  ggdist::stat_dots(side = "left", size = 2, color = "#FFFFFF00" )+
  stat_summary(fun=mean, geom="point", shape=20, size=2, color="black", fill="black") +
  scale_fill_manual(values = PatFRIDsGroup.fill.colors)+
  facet_wrap(.~Score, nrow = 2, strip.position = "left", scales = "free_y")+
  stat_compare_means(label = "..p.format..", label.x = 1.5, vjust = -0.1, hjust=0.5)+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        axis.ticks.x = element_blank(),
        axis.ticks.y = element_line(linewidth = 0.2),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_blank(), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
        axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
        legend.position = "none")
PatFRIDsGroup.radar.fig
save.fig.to.pptx(ggfig = PatFRIDsGroup.radar.fig, path=fig3.ppt.path, append=T,  vertical = F, img.width = 6, img.height = 3, as.image=save.as.image.in.ppt)

# 8.2. Compare functional scores by C03 exposure.
compare.radar.df2 <- subset(merged.radar.df, select=c("PatientId", "C03",  "Skill", "Reaction", "Sensation", "Strength", "Endurance", "Balance"))
compare.radar.df2.melt <- reshape2::melt(compare.radar.df2, id.vars = c("PatientId", "C03"), variable.name = "Score", value.name = "Value")
C03.colors <- c("#00A9FF", "#CD9600")

C03.radar.fig <- ggplot(data = compare.radar.df2.melt, aes(x=C03, y=Value, fill=C03))+
  geom_half_violin(side = "r", color=NA, alpha=0.35) +
  geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
  ggdist::stat_dots(side = "left", size = 2, color = "#FFFFFF00" )+
  stat_summary(fun=mean, geom="point", shape=20, size=2, color="black", fill="black") +
  scale_fill_manual(values = C03.colors)+
  facet_wrap(.~Score, nrow = 2, strip.position = "left", scales = "free_y")+
  stat_compare_means(label = "..p.format..", label.x = 1.5, vjust = -0.1, hjust=0.5)+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        axis.ticks.x = element_blank(),
        axis.ticks.y = element_line(linewidth = 0.2),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_blank(), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
        axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
        legend.position = "none")
C03.radar.fig
save.fig.to.pptx(ggfig = C03.radar.fig, path=fig3.ppt.path, append=T,  vertical = F, img.width = 6, img.height = 3, as.image=save.as.image.in.ppt)

# 8.3. Compare functional scores by N02 exposure.
compare.radar.df2 <- subset(merged.radar.df, select=c("PatientId", "N02",  "Skill", "Reaction", "Sensation", "Strength", "Endurance", "Balance"))
compare.radar.df2.melt <- reshape2::melt(compare.radar.df2, id.vars = c("PatientId", "N02"), variable.name = "Score", value.name = "Value")
N02.colors <- c("#00BE67", "#FF61CC")

table(compare.radar.df2$N02)

N02.radar.fig <- ggplot(data = compare.radar.df2.melt, aes(x=N02, y=Value, fill=N02))+
  geom_half_violin(side = "r", color=NA, alpha=0.35) +
  geom_half_boxplot(side = "r", errorbar.draw = FALSE, width=0.2, linewidth=0.2) +
  ggdist::stat_dots(side = "left", size = 2, color = "#FFFFFF00" )+
  stat_summary(fun=mean, geom="point", shape=20, size=2, color="black", fill="black") +
  scale_fill_manual(values = N02.colors)+
  facet_wrap(.~Score, nrow = 2, strip.position = "left", scales = "free_y")+
  stat_compare_means(label = "..p.format..", label.x = 1.5, vjust = -0.1, hjust=0.5)+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"),
        axis.ticks.x = element_blank(),
        axis.ticks.y = element_line(linewidth = 0.2),
        plot.caption = element_text(size = text.font.size, color = "black"),
        panel.grid.major = element_blank(), # add horizontal grid
        panel.grid.minor = element_blank(), # remove grid
        panel.background = element_rect(fill = "white", color = "grey", linewidth = 0.2), # remove background
        axis.line = element_line(colour = "black", linewidth = 0.2), # draw axis line in black
        legend.position = "none")
N02.radar.fig
save.fig.to.pptx(ggfig = N02.radar.fig, path=fig3.ppt.path, append=T,  vertical = F, img.width = 6, img.height = 3, as.image=save.as.image.in.ppt)

# 8.4. Radar chart: overall FRID exposure.
group.label.var <- "PatFRIDsGroup"
radar.compare.df <- data.frame()
for (group.level in levels(merged.radar.df[[group.label.var]])) {
  group.df <- merged.radar.df[merged.radar.df[[group.label.var]]==group.level, ]
  mean.df <- data.frame(Group=group.level, N=nrow(group.df), Skill=mean(group.df$Skill), Reaction=mean(group.df$Reaction), Sensation=mean(group.df$Sensation),
                        Strength=mean(group.df$Strength), Balance=mean(group.df$Balance), Endurance=mean(group.df$Endurance))
  radar.compare.df <- rbind(radar.compare.df, mean.df)
}
radar.compare.df$GroupLabel <- paste(radar.compare.df$Group, "/n(n=", radar.compare.df$N, ")", sep = "")

FRIDs.radar.df <- subset(radar.compare.df, select=c("Group", "Skill", "Endurance", "Balance", "Strength", "Sensation", "Reaction"))
FRIDs.radar.df$Group <- factor(FRIDs.radar.df$Group, levels = radar.compare.df$Group, labels = radar.compare.df$GroupLabel)

# shift the values of radar chart in order to show the between group differences more distinctly
radar.chart.value.shift <- 0.5
FRIDs.radar.df[, -1] <- FRIDs.radar.df[, -1] - radar.chart.value.shift

## calculate the range of radar chart
radar.chart.min <- round(floor(10*min(FRIDs.radar.df[, -1]))/10, 2)
radar.chart.max <- round(ceiling(10*max(FRIDs.radar.df[, -1])) /10, 2)
radar.chart.mid <- radar.chart.min+(radar.chart.max-radar.chart.min)/2
radar.chart.interval <- round((radar.chart.max-radar.chart.min)/2, 2) # this library only supports four intervals
radar.chart.axis.labels=seq(radar.chart.min, radar.chart.max, radar.chart.interval)+radar.chart.value.shift
groups.fill.color = PatFRIDsGroup.fill.colors

library(ggradar)
FRIDs.radar.fig <- ggradar(FRIDs.radar.df,
                           base.size = text.font.size/.pt,
                           grid.min = radar.chart.min,
                           grid.mid = radar.chart.mid,
                           grid.max =  radar.chart.max,
                           values.radar = radar.chart.axis.labels,
                           axis.line.colour = "gray60",
                           gridline.min.colour = "gray60",
                           gridline.mid.colour = "gray60",
                           gridline.max.colour = "gray60",
                           group.colours = groups.fill.color,
                           background.circle.colour = "white",
                           gridline.min.linetype = 1,
                           gridline.mid.linetype = 1,
                           gridline.max.linetype = 1,
                           group.line.width = 0.8,
                           group.point.size = 3,
                           legend.title = "Group",
                           legend.position = "bottom"
)+
  labs(title = paste("Radar Score between", group.label.var, "Groups"))+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"))
FRIDs.radar.fig

save.fig.to.pptx(ggfig = FRIDs.radar.fig, path=fig3.ppt.path, append=T,  vertical = F, img.width = 4, img.height = 4, as.image=save.as.image.in.ppt)

# 8.5. Radar chart: C03 exposure.
group.label.var <- "C03"
radar.compare.df <- data.frame()
for (group.level in levels(merged.radar.df[[group.label.var]])) {
  group.df <- merged.radar.df[merged.radar.df[[group.label.var]]==group.level, ]
  mean.df <- data.frame(Group=group.level, N=nrow(group.df), Skill=mean(group.df$Skill), Reaction=mean(group.df$Reaction), Sensation=mean(group.df$Sensation),
                        Strength=mean(group.df$Strength), Balance=mean(group.df$Balance), Endurance=mean(group.df$Endurance))
  radar.compare.df <- rbind(radar.compare.df, mean.df)
}
radar.compare.df$GroupLabel <- paste(radar.compare.df$Group, "/n(n=", radar.compare.df$N, ")", sep = "")

FRIDs.radar.df <- subset(radar.compare.df, select=c("Group", "Skill", "Endurance", "Balance", "Strength", "Sensation", "Reaction"))
FRIDs.radar.df$Group <- factor(FRIDs.radar.df$Group, levels = radar.compare.df$Group, labels = radar.compare.df$GroupLabel)

# shift the values of radar chart in order to show the between group differences more distinctly
radar.chart.value.shift <- 0.5
FRIDs.radar.df[, -1] <- FRIDs.radar.df[, -1] - radar.chart.value.shift

## calculate the range of radar chart
radar.chart.min <- round(floor(10*min(FRIDs.radar.df[, -1]))/10, 2)
radar.chart.max <- round(ceiling(10*max(FRIDs.radar.df[, -1])) /10, 2)
radar.chart.mid <- radar.chart.min+(radar.chart.max-radar.chart.min)/2
radar.chart.interval <- round((radar.chart.max-radar.chart.min)/2, 2) # this library only supports four intervals
radar.chart.axis.labels=seq(radar.chart.min, radar.chart.max, radar.chart.interval)+radar.chart.value.shift
groups.fill.color = C03.colors

library(ggradar)
FRIDs.radar.fig2 <- ggradar(FRIDs.radar.df,
                            base.size = text.font.size/.pt,
                            grid.min = radar.chart.min,
                            grid.mid = radar.chart.mid,
                            grid.max =  radar.chart.max,
                            values.radar = radar.chart.axis.labels,
                            axis.line.colour = "gray60",
                            gridline.min.colour = "gray60",
                            gridline.mid.colour = "gray60",
                            gridline.max.colour = "gray60",
                            group.colours = groups.fill.color,
                            background.circle.colour = "white",
                            gridline.min.linetype = 1,
                            gridline.mid.linetype = 1,
                            gridline.max.linetype = 1,
                            group.line.width = 0.8,
                            group.point.size = 3,
                            legend.title = "Group",
                            legend.position = "bottom"
)+
  labs(title = paste("Radar Score between", group.label.var, "Groups"))+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"))
FRIDs.radar.fig2
save.fig.to.pptx(ggfig = FRIDs.radar.fig2, path=fig3.ppt.path, append=T,  vertical = F, img.width = 4, img.height = 4, as.image=save.as.image.in.ppt)

# 8.6. Radar chart: N02 exposure.
group.label.var <- "N02"
radar.compare.df <- data.frame()
for (group.level in levels(merged.radar.df[[group.label.var]])) {
  group.df <- merged.radar.df[merged.radar.df[[group.label.var]]==group.level, ]
  mean.df <- data.frame(Group=group.level, N=nrow(group.df), Skill=mean(group.df$Skill), Reaction=mean(group.df$Reaction), Sensation=mean(group.df$Sensation),
                        Strength=mean(group.df$Strength), Balance=mean(group.df$Balance), Endurance=mean(group.df$Endurance))
  radar.compare.df <- rbind(radar.compare.df, mean.df)
}
radar.compare.df$GroupLabel <- paste(radar.compare.df$Group, "/n(n=", radar.compare.df$N, ")", sep = "")

FRIDs.radar.df <- subset(radar.compare.df, select=c("Group", "Skill", "Endurance", "Balance", "Strength", "Sensation", "Reaction"))
FRIDs.radar.df$Group <- factor(FRIDs.radar.df$Group, levels = radar.compare.df$Group, labels = radar.compare.df$GroupLabel)

# shift the values of radar chart in order to show the between group differences more distinctly
radar.chart.value.shift <- 0.5
FRIDs.radar.df[, -1] <- FRIDs.radar.df[, -1] - radar.chart.value.shift

## calculate the range of radar chart
radar.chart.min <- round(floor(10*min(FRIDs.radar.df[, -1]))/10, 2)
radar.chart.max <- round(ceiling(10*max(FRIDs.radar.df[, -1])) /10, 2)
radar.chart.mid <- radar.chart.min+(radar.chart.max-radar.chart.min)/2
radar.chart.interval <- round((radar.chart.max-radar.chart.min)/2, 2) # this library only supports four intervals
radar.chart.axis.labels=seq(radar.chart.min, radar.chart.max, radar.chart.interval)+radar.chart.value.shift
groups.fill.color = N02.colors

library(ggradar)
FRIDs.radar.fig4 <- ggradar(FRIDs.radar.df,
                            base.size = text.font.size/.pt,
                            grid.min = radar.chart.min,
                            grid.mid = radar.chart.mid,
                            grid.max =  radar.chart.max,
                            values.radar = radar.chart.axis.labels,
                            axis.line.colour = "gray60",
                            gridline.min.colour = "gray60",
                            gridline.mid.colour = "gray60",
                            gridline.max.colour = "gray60",
                            group.colours = groups.fill.color,
                            background.circle.colour = "white",
                            gridline.min.linetype = 1,
                            gridline.mid.linetype = 1,
                            gridline.max.linetype = 1,
                            group.line.width = 0.8,
                            group.point.size = 3,
                            legend.title = "Group",
                            legend.position = "bottom"
)+
  labs(title = paste("Radar Score between", group.label.var, "Groups"))+
  theme(text = element_text(size = text.font.size,  family="sans", color = "black"),
        plot.title = element_text(size = text.font.size*1.2, face="bold"),
        axis.title = element_text(size = text.font.size, color = "black", face="bold"),
        axis.text = element_text(size = text.font.size, color = "black"),
        strip.text = element_text(size = text.font.size, color = "black", face="bold"),
        legend.text = element_text(size = text.font.size, color = "black"))
FRIDs.radar.fig4
save.fig.to.pptx(ggfig = FRIDs.radar.fig4, path=fig3.ppt.path, append=T,  vertical = F, img.width = 4, img.height = 4, as.image=save.as.image.in.ppt)
