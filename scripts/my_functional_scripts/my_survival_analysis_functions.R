

############################################################################################################################################
## do survival analysis and return the figure
## following paras are optional and please reference the example below:
# PAD.surv.obj <- draw.survial.plot(surv.df=PAD.surv.df2, xlab.text="Time (years)", ylab.text="Free of events (%)", title.text="PAD by posthoc groups", 
#                                   font.size=10, legend.labs.texts=c(normal.temp.strip.text, lowered.temp.strip.text), 
#                                   legend.colors=c("#66C1A4", "#01B0F0"), show.censor.points=F)
############################################################################################################################################
draw.survial.plot <- function(surv.df, xlab.text, ylab.text, title.text, font.size, legend.labs.texts, legend.colors, show.censor.points){
  if (is.null(surv.df)||nrow(surv.df)==0||ncol(surv.df)<4){
    print("Invalidate data for survival analyses!")
    return()
  }
  
  if (!is.factor(surv.df[[2]])){
    surv.df[[2]] <- as.factor(surv.df[[2]])
  }
  
  if (missing(xlab.text)){
    xlab.text <- names(surv.df)[4]
  }
  
  if (missing(ylab.text)){
    ylab.text <- "Free of events (%)"
  }
  
  if (missing(title.text)){
    title.text <- paste(names(surv.df)[3], " by ", names(surv.df)[2], " (n=", nrow(surv.df), ")", sep = "")
  }
  
  if (missing(font.size)){
    font.size <- 10
  }
  
  if (missing(legend.labs.texts)){
    tst <- as.data.frame(table(surv.df[[2]]))
    if (grepl("(n=", tst$Var1[1], fixed = T)){
      legend.labs.texts <- tst$Var1
    } else {
      legend.labs.texts <- c()
      for (n.row in 1:nrow(tst)) {
        legend.labs.texts <- c(legend.labs.texts, paste(tst$Var1[n.row], " (n=", tst$Freq[n.row],  ")", sep = ""))
      }
    }
  }
  
  if (missing(legend.colors)){
    legend.colors <- gg_color_hue(length(unique(surv.df[[2]])))
  }
  
  if (missing(show.censor.points)){
    show.censor.points <- F
  }  
  
  names(surv.df) <- c("PatientId", "Group", "Status", "Time")
  
  library("survminer")
  library(survival)
  surv_diff <- survdiff(Surv(Time, Status) ~ Group, data = surv.df)
  p.val <- specify_decimal(1 - pchisq(surv_diff$chisq, length(surv_diff$n) - 1), 3)
  surv_diff_text <- paste("Log-rank p=", p.val, sep = "")
  surv.fit <- survfit(Surv(Time, Status) ~ Group, data = surv.df)
  
  ## calculate the lower limit of y axis
  events.props.min <- floor(min(surv.fit$lower)*100)/100
  
  survplot <- ggsurvplot(
    surv.fit,                     # survfit object with calculated statistics.
    data = surv.df,
    ylim=c(events.props.min, 1.0), # set the range of y axis
    pval = T,             # show p-value of log-rank test.
    pval.coord = c(0, mean(c(events.props.min, 1.0))), # p-value location
    pval.size = font.size/.pt*1.2, # adjust p-value size
    break.time.by = 1,             # Set break times (e.g., every 1 unit of time).
    censor=show.censor.points, #remove the “+” sign that indicate censored data, subjects were alive at various time points
    risk.table = T,       # show numbers of patients at risks
    risk.table.col = "strata", # Change risk table color by groups
    risk.table.y.text = F,
    fontsize = font.size/.pt,
    xlab = xlab.text, # customize X axis label
    ylab = ylab.text, # customize X axis label
    title = title.text,
    legend.labs = legend.labs.texts,    # change legend labels.
    palette = legend.colors,
    ggtheme = theme(text = element_text(size = font.size,  family="sans", color = "black"), 
                    plot.title = element_text(size = font.size*1.2, face="bold"),
                    plot.caption = element_text(size = font.size, color = "black"),
                    axis.title = element_text(size = font.size, color = "black", face="bold"),
                    axis.text = element_text(size = font.size, color = "black"),
                    strip.text = element_text(size = font.size, color = "black", face="bold"),
                    legend.text = element_text(size = font.size, color = "black"),
                    panel.grid.major = element_blank(), # remove vertical grid
                    panel.grid.minor = element_blank(), # remove grid
                    panel.background = element_blank(), # remove background
                    axis.line = element_line(colour = "black"), # draw axis line in black
                    legend.position = "top")
  )
  return(survplot)
}

