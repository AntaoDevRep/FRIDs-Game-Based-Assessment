######---- A script for feature extration of Gamification data sets -------------------------------------- ######
######----   created by Antao Ming on 08.02.2024 


###### -/-/- Section 1: Global Functions -------------------------------------- ######

#### Global-1: Private function to convert a feature matrix into one row with extended columns consisted of different features --####
## Input: 
#- features.matrix: a data table including game values
## Output: 
#- row.feature: a data table with only one row including different game feature values
###------ Created on 2024-03-07
convert.feature.in.row <- function(features.matrix){
  col.names <- colnames(features.matrix)
  row.count <- rownames(features.matrix)
  
  row.feature <- c()
  row.feature.names <- c()
  for (row in 1:nrow(features.matrix)) {
    if (row == 1){
      row.feature <- features.matrix[row, ]
      row.feature.names <- paste(col.names, rownames(features.matrix)[row], sep = "") 
    } else {
      row.feature <- cbind(row.feature, features.matrix[row, ])
      row.feature.names <- c(row.feature.names, paste(col.names, rownames(features.matrix)[row], sep = "") )
    }
  }
  names(row.feature) <- row.feature.names
  return(row.feature)
}


#### Global-2: Global function to get a content overview of the data folder --####
## Input: 
#- game.dataset.path: the path of the data set folder that contains lots of game session data sets
#- game.dataset.path: for example: "C:/local_work_ming/study - gamification/IQ-Game Test Data/Neuro NCS Game Dataset - v2-2023-07-18"
## Output: 
#- dataset.overview: a data frame as below
# ProbandId OriginalProbandId SessionNo             TestId TestPosition   TestDate TestTime CAL REA AC BFL BFR CP IJ Radar
# 1      P073                           1 P073D051022T085448      Unknown 2022-10-05 08:54:48   x   x  x   x   x  x  x     x
# 2      P074                           1 P074D290922T085323      Unknown 2022-09-29 08:53:23   x   x  x   x   x  x  x     x
# 3      P076                           1 P076D150223T085336      Unknown 2023-02-15 08:53:36       x  x   x   x  x  x     x
#- ------------------------------------------------------------------------------------------------------------------------------
###------ Created on 2024-03-27
GET.IQGame.Dataset.Overview <- function(game.dataset.path, subfolder.included=F){
  ## probands with two IDs: merge the first ID dataset to the second one and delete the first ID
  exclude.repeated.ID.df <- data.frame(FirstId=c("P039", "P040", "P045", "P046", "P070", "P078", "P079", "P091", "P103",  "P291", "P298", "P292", "P133", "P219", "P256", "P259"),
                                       SecondId=c("P255", "P254", "P321", "P320", "P309", "P314", "P238", "P560", "P234", "P107", "P114", "P116", "P281", "P269", "P290", "P297"))
  Remove.Repeated.ID.enabled <- T ## remove the repeated probandId?
  
  dataset.folders <- list.files(game.dataset.path)
  if (!length(dataset.folders)>0){
    print(paste("Warning: no data was found under the path:", game.dataset.path))
    return()
  }
  
  if (subfolder.included){
    print("!!! --- Game Data of Subfolders is been scanned as well !!!!!!!! ")
    adj.dataset.paths <- c()
    dataset.folders.for.ID.generation <- c()
    for(folder in dataset.folders){
      if (!grepl("IQGame", folder, fixed = T)){
        sub_folders <- list.files(paste(game.dataset.path, folder, sep = "/"))
        if (length(sub_folders)>0){
          for(sub_folder in sub_folders){
            if (!grepl("IQGame", sub_folder, fixed = T)){
              print(paste("No IQ-Game data was found even under subfolder:", paste(game.dataset.path, folder, sub_folder, sep = "/")))
            } else {
              adj.dataset.paths <- c(adj.dataset.paths, paste(folder, sub_folder, sep = "/"))
              dataset.folders.for.ID.generation <- c(dataset.folders.for.ID.generation, sub_folder)
            }
          }
        }
      } else {
        adj.dataset.paths <- c(adj.dataset.paths, folder)
        dataset.folders.for.ID.generation <- c(dataset.folders.for.ID.generation, folder)
      }
    }
    dataset.folders <- adj.dataset.paths
  } else {
    if (length(dataset.folders[!grepl("IQGame", dataset.folders)])>0){
      dataset.folders <- dataset.folders[grepl("IQGame", dataset.folders)]
      print(paste("Warning: exclude data set with a folder name without IQGame", dataset.folders[!grepl("IQGame", dataset.folders)]))
    }
    dataset.folders.for.ID.generation <- dataset.folders
  }
  
  dataset.folder.paths <- paste(game.dataset.path, dataset.folders, sep = "/")
  print(paste("Total", length(dataset.folder.paths), "of game datasets was found under the path", game.dataset.path))
  
  if (length(dataset.folders.for.ID.generation)!=length(dataset.folders)){
    print(paste("Error: unequal numbers of foldler pathes and ID array:",length(dataset.folders.for.ID.generation), "out of", length(dataset.folders)))
    return()
  }
  
  dataset.report <- data.frame()
  for(dataset.index in 1: length(dataset.folder.paths)){
    #for(dataset.index in 1: 5){
    test.folder.name <- dataset.folders.for.ID.generation[dataset.index]
    game.data.path <- dataset.folder.paths[dataset.index]
    #print(" --------------- found dataset: ------------------------ ")
    # proband.id <-  substring(test.folder.name, 1 , 4) fix the bug that longer ID can not be extracted, such as "P10002...."
    first.chara <- substring(test.folder.name, 1, 1)
    if (first.chara=="P"){
      proband.id <- paste("P", sub(".*P(.*?)D.*", "\\1", test.folder.name), sep = "")
      test.id <- paste("P", sub(".*P(.*?)IQGame.*", "\\1", test.folder.name), sep = "")
    } else {
      print(" --------------- found invalid dataset with unformated Test-ID: ------------------------ ")
      print(game.data.path)
    }
    
    if (grepl("sitting", game.data.path, fixed = T)){
      test.position <- "Sit"
    } else if(grepl("standing", game.data.path, fixed = T)) {
      test.position <- "Stand"
    } else {
      test.position <- "Unknown"
    }
    timestamp.str <- sub(".*D(.*?)IQGame.*", "\\1", test.folder.name)
    timestamp <- as.POSIXct(timestamp.str, format= "%d%m%yT%H%M%S", tz="UTC")
    date.str <- as.Date(timestamp)
    time.str <- substr(timestamp, 12, 19)
    #print(paste("Proband: ", proband.id, " TestID: ", test.id))
    
    if (proband.id %in% exclude.repeated.ID.df$FirstId && Remove.Repeated.ID.enabled){
      original.id <- proband.id
      proband.id <- exclude.repeated.ID.df[exclude.repeated.ID.df$FirstId==original.id, "SecondId"]
      test.id <- gsub(original.id, proband.id, test.id)
    } else {
      original.id <- ""
    }
    per.test.report <- data.frame(ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                                  CAL="", REA="", AC="", BFL="", BFR="", CP="", IJ="", Radar="", Path=game.data.path)
    
    # check saved games from one test session
    test.file.names <- list.files(path=game.data.path)
    
    if ("AFS-Sd.csv" %in% test.file.names && "AFS-Zf.csv" %in% test.file.names && "AFS-Ad.csv" %in% test.file.names){
      per.test.report$AC="x"
    }
    
    if ("FBS-Sd.csv" %in% test.file.names && "FBS-Zf.csv" %in% test.file.names && "FBS-Ad.csv" %in% test.file.names){
      per.test.report$CP="x"
    }
    
    if ("JUMP-Sd.csv" %in% test.file.names && "JUMP-Zf.csv" %in% test.file.names && "JUMP-Ad.csv" %in% test.file.names){
      per.test.report$IJ="x"
    }
    
    if ("BalloonGameSettingLM.csv" %in% test.file.names && "BalloonGameTaskSummariesLM.csv" %in% test.file.names && "BalloonGameFrameRecordsLM.csv" %in% test.file.names){
      per.test.report$BFL="x"
    }
    
    if ("BalloonGameSettingRM.csv" %in% test.file.names && "BalloonGameTaskSummariesRM.csv" %in% test.file.names && "BalloonGameFrameRecordsRM.csv" %in% test.file.names){
      per.test.report$BFR="x"
    }
    
    if ("Calibrations.csv" %in% test.file.names){
      per.test.report$CAL="x"
    }
    
    if ("Reactions1.csv" %in% test.file.names){
      per.test.report$REA="x"
    }
    
    if (per.test.report$AC[1]=="x" && per.test.report$BFL[1]=="x" && per.test.report$BFR[1]=="x" && per.test.report$CP[1]=="x" && per.test.report$IJ[1]=="x"){
      per.test.report$Radar="x"
    }
    dataset.report <- rbind(dataset.report, per.test.report)
  }
  
  ## add session number per proband
  dataset.report <- dataset.report[order(dataset.report$ProbandId, dataset.report$TestDate, dataset.report$TestTime), ]
  for (prob.id in unique(dataset.report$ProbandId)) {
    per.proband.df <- subset(dataset.report, ProbandId==prob.id)
    dataset.report[dataset.report$ProbandId==prob.id, "SessionNo"] <- seq(1, nrow(per.proband.df), 1)
  }
  n.col.session.no <- which(colnames(dataset.report)=="SessionNo")
  dataset.report <- cbind(dataset.report[, c(1:2)],  dataset.report$SessionNo, dataset.report[, -c(1:2, n.col.session.no)] )
  names(dataset.report)[3] <- "SessionNo"
  return(dataset.report)
}


#### Global-3: Global function to add a Session No per proband to a data frame ----------------------------------------------####
## Input: 
#- df: the orignial data frame with at least columns: "ProbandId", "TestDate", "TestTime", for example
# ProbandId OriginalProbandId TestId TestPosition   TestDate TestTime sectionNr   signal1   signal2   signal3   signal4
# 1      P073                 P073D051022T085448          Sit 2022-10-05 08:54:48         1 0.9431497 0.8194234 0.7034307 0.7226748
# 2      P074                 P074D290922T085323          Sit 2022-09-29 08:53:23         1 0.9098051 0.7860851 0.6867638 0.7244753
# 3      P076                 P076D150223T085336          Sit 2023-02-15 08:53:36         1 0.9933856 0.8695711 1.0043620 0.9900150
## Output: 
#- df: a data frame as below
# ProbandId OriginalProbandId SessionNo             TestId TestPosition   TestDate TestTime sectionNr   signal1   signal2   signal3   signal4
# 1      P073                           1 P073D051022T085448          Sit 2022-10-05 08:54:48         1 0.9431497 0.8194234 0.7034307 0.7226748
# 2      P074                           1 P074D290922T085323          Sit 2022-09-29 08:53:23         1 0.9098051 0.7860851 0.6867638 0.7244753
# 3      P076                           1 P076D150223T085336          Sit 2023-02-15 08:53:36         1 0.9933856 0.8695711 1.0043620 0.9900150
###------ Created on 2024-03-27
#- ------------------------------------------------------------------------------------------------------------------------------
Add.Session.No.Func <- function(df){
  if (!"ProbandId" %in% names(df) || !"TestDate" %in% names(df) || !"TestTime" %in% names(df)){
    print("Error: required colummns are not provided!!")
    return()
  }
  df <-df[order(df$ProbandId, df$TestDate, df$TestTime), ]
  for (prob.id in unique(df$ProbandId)) {
    per.proband.df <- subset(df, ProbandId==prob.id)
    df[df$ProbandId==prob.id, "SessionNo"] <- seq(1, nrow(per.proband.df), 1)
  }
  n.col.session.no <- which(colnames(df)=="SessionNo")
  df <- cbind(df[, c(1:2)],  df$SessionNo, df[, -c(1:2, n.col.session.no)] )
  names(df)[3] <- "SessionNo"
  return(df)
}

#### Global-4: Global function to extract radar scores from a single game data set  -----------------------------------------####
## Input: 
#- single.data.set.path: the path of the data set folder, e.g., "C:/local_work_ming/study - gamification/IQ-Game Test Data/Neuro NCS Game Dataset - v2-2023-07-18/P073D051022T085448IQGame"
#- single.data.set.folder.name: the name of the data set folder, e.g., "P073D051022T085448IQGame"
## Output: 
#- A data frame including one row of radar scores, e.g.,
# ProbandId OriginalProbandId             TestId TestPosition   TestDate TestTime     Skill  Skill.AC Skill.BFL Skill.BFR Skill.CP  Skill.IJ
# 1      P073                   P073D051022T085448          Sit 2022-10-05 08:54:48 0.8672306 0.7857143 0.9166667 0.9166667    0.875 0.8421053
# Reaction Reaction.Finger Reaction.AC1 Reaction.AC2 Reaction.CP Sensation Sensation.AC Sensation.BFL Sensation.BFR Sensation.CP Sensation.IJ
# 1 0.7014399       0.6014152    0.8195452    0.5898661   0.7949331  0.631324    0.5192234     0.4307082     0.5026944    0.8526781    0.8513158
# Strength Strength.AC Strength.BFL Strength.BFR Strength.CP Strength.IJ Endurance Endurance.AC Endurance.CP Endurance.IJ   Balance Balance.Two.Feet
# 1 0.9416667           1            1    0.8333333           1       0.875 0.6538167    0.2666667    0.8526781    0.8421053 0.7730682        0.8879545
# Balance.One.Foot
# 1        0.6581818
# Done: adjust the balance score calculation according to the playing position !!!
# TODO now only data sets with all four games are possible to extract radar scores using this function!!
###------ Created on 2024-03-27
#- ------------------------------------------------------------------------------------------------------------------------------
GET.Radar.Scores.Func <- function(single.data.set.path, single.data.set.folder.name){
  ## probands with two IDs: merge the first ID dataset to the second one and delete the first ID
  exclude.repeated.ID.df <- data.frame(FirstId=c("P039", "P040", "P045", "P046", "P070", "P078", "P079", "P091", "P103",  "P291", "P298", "P292", "P133", "P219", "P256", "P259"),
                                       SecondId=c("P255", "P254", "P321", "P320", "P309", "P314", "P238", "P560", "P234", "P107", "P114", "P116", "P281", "P269", "P290", "P297"))
  Remove.Repeated.ID.enabled <- T ## remove the repeated probandId?
  
  skill.score.names <- c("Skill.AC", "Skill.BFL", "Skill.BFR", "Skill.CP", "Skill.IJ")
  reaction.score.names <- c("Reaction.Finger", "Reaction.AC1", "Reaction.AC2", "Reaction.CP")
  sensation.score.names <- c("Sensation.AC", "Sensation.BFL", "Sensation.BFR", "Sensation.CP", "Sensation.IJ")
  strength.score.names <- c("Strength.AC", "Strength.BFL", "Strength.BFR", "Strength.CP", "Strength.IJ")
  endurance.score.names <- c("Endurance.AC", "Endurance.CP", "Endurance.IJ")
  balance.score.names <- c("Balance.Two.Feet", "Balance.One.Foot")
  
  if (!file.exists(single.data.set.path)){
    print(paste("Error: invalid data path:", single.data.set.path))
    return()
  }
  
  game.files <- list.files(single.data.set.path)
  if (!length(game.files)>0){
    print(paste("Warning: no data was found under the path:", single.data.set.path))
    return()
  }
  dataset.folder.paths <- paste(single.data.set.path, game.files, sep = "/")
  #return(dataset.folder.paths)
  
  if (!"AFS-Sd.csv" %in% game.files || !"FBS-Ad.csv" %in% game.files || !"JUMP-Ad.csv" %in% game.files || !"BalloonGameSettingLM.csv" %in% game.files || !"BalloonGameSettingRM.csv" %in% game.files){
    print(paste("Error: not all game data has been provided!", single.data.set.path))
    return()
  }
  
  print(" --------------- Extract Radar Scores from the dataset: ------------------------ ")
  
  # 查找子字符串 "IQGame" 的起始位置
  start_position <- regexpr("IQGame", single.data.set.folder.name)
  # 计算 IQGame 之前的字符数, 起始位置减1，因起始位置从1开始
  num_characters_before_IQGame <- start_position - 1
  
  proband.id <- substring(single.data.set.folder.name, 1 , (num_characters_before_IQGame-14))
  test.id <- substring(single.data.set.folder.name, 1, num_characters_before_IQGame)

  # proband.id <- substring(single.data.set.folder.name, 1 , 4)
  # test.id <- substring(single.data.set.folder.name, 1, 18)
  
  ##TODO optimize the sit-stand checking function
  test.position <- "Sit"
  if(grepl("standing", single.data.set.path, fixed = T)||grepl("Standing", single.data.set.path, fixed = T)||grepl("stand", single.data.set.path, fixed = T)||grepl("Stand", single.data.set.path, fixed = T)) {
    test.position <- "Stand"
  } 
  
  timestamp <- as.POSIXct(substring(single.data.set.folder.name, (num_characters_before_IQGame-13), (num_characters_before_IQGame-1)), format= "D%d%m%yT%H%M%S", tz="UTC")
  #timestamp <- as.POSIXct(substring(single.data.set.folder.name, 6, 18), format= "%d%m%yT%H%M%S", tz="UTC")
  
  date.str <- as.Date(timestamp)
  time.str <- substr(timestamp, 12, 19)
  print(paste("Proband: ", proband.id, " TestID: ", test.id))
  
  if (proband.id %in% exclude.repeated.ID.df$FirstId && Remove.Repeated.ID.enabled){
    original.id <- proband.id
    proband.id <- exclude.repeated.ID.df[exclude.repeated.ID.df$FirstId==original.id, "SecondId"]
    test.id <- gsub(original.id, proband.id, test.id)
  } else {
    original.id <- ""
  }
  
  scores <- data.frame(ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str)
  
  afs.game.setting.file <- paste(single.data.set.path, "AFS-Sd.csv", sep = "/")
  afs.task.summary.file <- paste(single.data.set.path, "AFS-Zf.csv", sep = "/")
  afs.frame.records.file <- paste(single.data.set.path, "AFS-Ad.csv", sep = "/")
  
  if (file.exists(afs.game.setting.file)){
    afs.game.setting.df <- read.csv(file=afs.game.setting.file, header=TRUE, sep=',')
    afs.task.summary.df <- read.csv(file=afs.task.summary.file, header=TRUE, sep=',')
    afs.frame.records.df <- read.csv(file=afs.frame.records.file, header=TRUE, sep=',')
  } else {
    print(paste("!---------- No apple game data found by proband:", test.id, "---------"))
  }
  
  bfs.left.game.setting.file <- paste(single.data.set.path, "BalloonGameSettingLM.csv", sep = "/")
  bfs.left.task.summary.file <- paste(single.data.set.path, "BalloonGameTaskSummariesLM.csv", sep = "/")
  bfs.left.frame.records.file <- paste(single.data.set.path, "BalloonGameFrameRecordsLM.csv", sep = "/")
  
  if (file.exists(bfs.left.game.setting.file)){
    bfs.left.game.setting.df <-  read.csv(file=bfs.left.game.setting.file, header=TRUE, sep=',')
    bfs.left.task.summary.df <-  read.csv(file=bfs.left.task.summary.file, header=TRUE, sep=',')
    bfs.left.frame.records.df <- read.csv(file=bfs.left.frame.records.file, header=TRUE, sep=',')
  } else{
    print(paste("!---------- No balloon game left data found by proband:", test.id, "---------"))
  }
  
  bfs.right.game.setting.file <- paste(single.data.set.path, "BalloonGameSettingRM.csv", sep = "/")
  bfs.right.task.summary.file <- paste(single.data.set.path, "BalloonGameTaskSummariesRM.csv", sep = "/")
  bfs.right.frame.records.file <- paste(single.data.set.path, "BalloonGameFrameRecordsRM.csv", sep = "/")
  
  if (file.exists(bfs.right.game.setting.file)){
    bfs.right.game.setting.df <- read.csv(file= bfs.right.game.setting.file, header=TRUE, sep=',')
    bfs.right.task.summary.df <- read.csv(file= bfs.right.task.summary.file, header=TRUE, sep=',')
    bfs.right.frame.records.df <- read.csv(file=bfs.right.frame.records.file, header=TRUE, sep=',')
  } else{
    print(paste("!---------- No balloon game right data found by proband:", test.id, "---------"))
  }
  
  fbs.game.setting.file <- paste(single.data.set.path, "FBS-Sd.csv", sep = "/")
  fbs.task.summary.file <- paste(single.data.set.path, "FBS-Zf.csv", sep = "/")
  fbs.frame.records.file <- paste(single.data.set.path, "FBS-Ad.csv", sep = "/")
  
  if (file.exists(fbs.game.setting.file)){
    fbs.game.setting.df <- read.csv(file= fbs.game.setting.file, header=TRUE, sep=',')
    fbs.task.summary.df <- read.csv(file= fbs.task.summary.file, header=TRUE, sep=',')
    fbs.frame.records.df <- read.csv(file=fbs.frame.records.file, header=TRUE, sep=',')
  } else {
    print(paste("!---------- No cross pressure game data found by proband:", test.id, "---------"))
  }
  
  jps.game.setting.file <- paste(single.data.set.path, "JUMP-Sd.csv", sep = "/")
  jps.task.summary.file <- paste(single.data.set.path, "JUMP-Zf.csv", sep = "/")
  jps.frame.records.file <- paste(single.data.set.path, "JUMP-Ad.csv", sep = "/")
  
  if (file.exists(jps.game.setting.file)){
    jps.game.setting.df <- read.csv(file= jps.game.setting.file, header=TRUE, sep=',')
    jps.task.summary.df <- read.csv(file= jps.task.summary.file, header=TRUE, sep=',')
    jps.frame.records.df <- read.csv(file=jps.frame.records.file, header=TRUE, sep=',')
  } else {
    print(paste("!---------- No island jump game data found by proband:", test.id, "---------"))
  }
  
  calibration.file <- paste(single.data.set.path, "Calibrations.csv", sep = "/")
  if (file.exists(calibration.file)){
    calibration.df <- read.csv(file=calibration.file, header=TRUE, sep=',')
  } else {
    calibration.df <- NULL
    print(paste("WARNING: no Calibration data was found for proband -> P", test.id))
  }
  
  reaction1.file <- paste(single.data.set.path, "Reactions1.csv", sep = "/")
  reaction2.file <- paste(single.data.set.path, "Reactions2.csv", sep = "/")
  if (file.exists(reaction2.file)){
    reaction.df <- read.csv(file=reaction2.file, header=TRUE, sep=',')
    #print(paste("WARNING: Use the second reaction test data by proband -> P", test.id))
  } else if (file.exists(reaction1.file)){
    reaction.df <- read.csv(file=reaction1.file, header=TRUE, sep=',')
    #print(paste("WARNING: Use the first reaction test data by proband -> P", test.id))
  } else {
    reaction.df <- NULL
    print(paste("WARNING: no Reaction data was found for proband -> P", test.id))
  }
  
  certificate.df <- NULL
  orignial.game.score <- NULL
  for (assumed.folder in single.data.set.path) {
    if (is.null(certificate.df)){
      certificate.file <- paste(assumed.folder, "Ergebnisurkunde.csv", sep = "/")
      if (file.exists(certificate.file)){
        certificate.df <- read.csv(file=certificate.file, header=TRUE, sep=',')
      } else {
        certificate.df <- NULL
        print(paste("WARNING: no Result Certificate data was found for proband -> P", test.id))
      }
    }
    
    if (is.null(orignial.game.score)){
      library(XML)
      orignial.game.score.file <- paste(assumed.folder, "Spielauswertung.xml", sep = "/")
      if (file.exists(orignial.game.score.file)){
        # LOADING TRANSFORMED XML INTO R DATA FRAME
        orignial.game.score<-xmlParse(orignial.game.score.file)
      } else {
        orignial.game.score <- NULL
        print(paste("WARNING: no orignial game score was found for proband -> P", test.id))
      }
    }
  }
  
  ##--------- Skill related parameters -------------------------------------------------------------------------------------------------------------
  # Apple-Catch game: collected apple count
  apple.count <- nrow(afs.task.summary.df[afs.task.summary.df$appleIsCaught == "True",])
  afs.success.rate <- apple.count/nrow(afs.task.summary.df)
  
  # Balloon-Flying game: collected smiley count
  bfs.left.smiley.count <- nrow(bfs.left.task.summary.df[bfs.left.task.summary.df$taskIsCompleted == "True",])
  bfs.left.success.rate <- bfs.left.smiley.count/nrow(bfs.left.task.summary.df)
  bfs.right.smiley.count <- nrow(bfs.right.task.summary.df[bfs.right.task.summary.df$taskIsCompleted == "True",])
  bfs.right.success.rate <- bfs.right.smiley.count/nrow(bfs.right.task.summary.df)
  
  # Cross-Pressure game: succeed tasks
  fbs.smiley.count <- nrow(fbs.task.summary.df[fbs.task.summary.df$taskIsCompleted == "True",])
  fbs.success.rate <- fbs.smiley.count/nrow(fbs.task.summary.df)
  
  # Island-jUMP game: tasks/attempts
  if (nrow(jps.task.summary.df) < 16){
    jps.success.rate <- 1
  } else {
    jps.success.rate <- 16/nrow(jps.task.summary.df)
  }
  

  skill.score <- (afs.success.rate + bfs.left.success.rate + bfs.right.success.rate + fbs.success.rate + jps.success.rate)/5
  scores <- cbind(scores, skill.score, afs.success.rate, bfs.left.success.rate, bfs.right.success.rate, fbs.success.rate, jps.success.rate)
  
  ##--------- Reaction related parameters -------------------------------------------------------------------------------------------------------------
  # Finger reaction time
  if (is.null(reaction.df)){
    finger.reaction.score <- NA
    print(paste("WARNING: unable to find data to calculate the finger reaction time by proband ->", test.id))
  } else {
    if (ncol(reaction.df) == 1){
      reaction.records <- strsplit(as.character(reaction.df[1, 1]), "/t")[[1]]
      finger.reaction.time <- reaction.records[length(reaction.records)]
    } else {
      finger.reaction.time <- reaction.df$average[1]
    }
    
    if (!is.numeric(finger.reaction.time)){
      finger.reaction.time <- as.numeric(finger.reaction.time)
    }
    
    if (finger.reaction.time > 2){
      finger.reaction.score <- 0
    } else {
      finger.reaction.score <- (2-finger.reaction.time)/2
    }
  }
  
  # Apple-Catch game: reaction time
  afs.sum.reaction.time <- 0
  afs.sum.anticipation.time <- 0
  for (afs.index in 1:nrow(afs.task.summary.df)) {
    if (afs.task.summary.df$timeForReaction[afs.index]<=0){
      afs.sum.reaction.time <- afs.sum.reaction.time + afs.task.summary.df$maxAllowedTimeAppleFalls[afs.index]
    } else {
      afs.sum.reaction.time <- afs.sum.reaction.time + afs.task.summary.df$timeForReaction[afs.index]
    }
    if (afs.task.summary.df$timeToIdealArea[afs.index]<=0){
      afs.sum.anticipation.time <- afs.sum.anticipation.time + afs.task.summary.df$maxAllowedTimeAppleFalls[afs.index]
    } else {
      afs.sum.anticipation.time <- afs.sum.anticipation.time + afs.task.summary.df$timeToIdealArea[afs.index]
    }
  }
  afs.reaction.time <- afs.sum.reaction.time/nrow(afs.task.summary.df)
  if (afs.reaction.time > 3){
    afs.reaction.time.score <- 0
  } else {
    afs.reaction.time.score <- (3 - afs.reaction.time)/3
  }
  
  # Apple-Catch game: anticipation time
  afs.anticipation.time <- afs.sum.anticipation.time/nrow(afs.task.summary.df)
  if (afs.anticipation.time > 5){
    afs.anticipation.time.score <- 0
  } else {
    afs.anticipation.time.score <- (5 - afs.anticipation.time)/5
  }
  
  # Cross-Pressure game: anticipation time
  fbs.sum.anticipation.time <- 0
  for (fbs.index in 1:nrow(fbs.task.summary.df)) {
    if (fbs.task.summary.df$reactionTime[fbs.index] > 10){
      fbs.sum.anticipation.time <- fbs.sum.anticipation.time + 4.5
    } else {
      fbs.sum.anticipation.time <- fbs.sum.anticipation.time + fbs.task.summary.df$reactionTime[fbs.index]
    }
  }
  fbs.anticipation.time <- fbs.sum.anticipation.time/nrow(fbs.task.summary.df)
  if (fbs.anticipation.time > 10){
    fbs.anticipation.time.score <- 0
  } else {
    fbs.anticipation.time.score <- (10 - afs.anticipation.time)/10
  }
  
  if (is.na(finger.reaction.score)){
    reaction.score <- (afs.reaction.time.score + afs.anticipation.time.score + fbs.anticipation.time.score)/3
  } else {
    reaction.score <- (finger.reaction.score + afs.reaction.time.score + afs.anticipation.time.score + fbs.anticipation.time.score)/4
  }
  scores <- cbind(scores, reaction.score, finger.reaction.score, afs.reaction.time.score, afs.anticipation.time.score, fbs.anticipation.time.score)
  
  ##--------- Sensation related parameters -------------------------------------------------------------------------------------------------------------
  # Apple-Catch game: final distance
  apple.car.distance.sum <- 0 
  for (afs.index in 1: nrow(afs.task.summary.df)) {
    apple.car.distance.sum <- apple.car.distance.sum + abs(afs.task.summary.df$endPositionCar[afs.index] - afs.task.summary.df$applePositionX[afs.index])
  }
  apple.car.distance <- apple.car.distance.sum / nrow(afs.task.summary.df)
  if (apple.car.distance > 1.5){
    apple.car.distance.score <- 0
  } else {
    apple.car.distance.score <- 1 - apple.car.distance/1.5
  }
  
  # Balloon-Flying game: smiley collection distance
  distance.to.smiley <- 0
  for (bfs.index in 1:nrow(bfs.left.task.summary.df)) {
    distance.in.mission <- 0
    if (bfs.left.task.summary.df$SubSmiley1CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.left.task.summary.df$SubSmiley1CollectedDistanceY[bfs.index])
    }
    if (bfs.left.task.summary.df$SubSmiley2CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.left.task.summary.df$SubSmiley2CollectedDistanceY[bfs.index])
    }
    if (bfs.left.task.summary.df$SubSmiley3CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.left.task.summary.df$SubSmiley3CollectedDistanceY[bfs.index])
    }
    distance.to.smiley <- distance.to.smiley + distance.in.mission/3
  }
  bfs.left.smiley.distance <- distance.to.smiley/nrow(bfs.left.task.summary.df)
  if (bfs.left.smiley.distance > 1){
    bfs.left.smiley.distance.score <- 0
  } else {
    bfs.left.smiley.distance.score <- 1 - bfs.left.smiley.distance
  }
  
  distance.to.smiley <- 0
  for (bfs.index in 1:nrow(bfs.right.task.summary.df)) {
    distance.in.mission <- 0
    if (bfs.right.task.summary.df$SubSmiley1CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.right.task.summary.df$SubSmiley1CollectedDistanceY[bfs.index])
    }
    if (bfs.right.task.summary.df$SubSmiley2CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.right.task.summary.df$SubSmiley2CollectedDistanceY[bfs.index])
    }
    if (bfs.right.task.summary.df$SubSmiley3CollectedDistanceY[bfs.index]==0){
      distance.in.mission <- distance.in.mission + 1
    } else {
      distance.in.mission <- distance.in.mission + abs(bfs.right.task.summary.df$SubSmiley3CollectedDistanceY[bfs.index])
    }
    distance.to.smiley <- distance.to.smiley + distance.in.mission/3
  }
  bfs.right.smiley.distance <- distance.to.smiley/nrow(bfs.right.task.summary.df)
  if (bfs.right.smiley.distance > 1){
    bfs.right.smiley.distance.score <- 0
  } else {
    bfs.right.smiley.distance.score <- 1 - bfs.right.smiley.distance
  }
  
  # Cross-Pressure game: time in ideal pressure zone
  no.error.time.sum <- 0
  for (fbs.index in 1:nrow(fbs.task.summary.df)) {
    if (fbs.task.summary.df$reactionTime[fbs.index] > 0 && fbs.task.summary.df$executionTime[fbs.index] > 0){
      no.error.time.sum <- no.error.time.sum + 4.5 - fbs.task.summary.df$errorTime[fbs.index] 
    }
  }
  no.error.time <- no.error.time.sum/nrow(fbs.task.summary.df)
  no.error.time.score <- no.error.time/4.5
  
  # Island-Jump game: deviation from the ideal pressure
  jps.pressure.deviation.sum <- 0
  valid.tasks <- 0
  for (jps.index in 1:nrow(jps.task.summary.df)) {
    if (jps.task.summary.df$jumpedTo[jps.index] != "SamePosition"){
      valid.tasks <- valid.tasks + 1
      jps.pressure.deviation.sum <- jps.pressure.deviation.sum + abs(jps.task.summary.df$idealPressure[jps.index] - jps.task.summary.df$realPressure[jps.index])
    }
  }
  jps.pressure.deviation <- jps.pressure.deviation.sum/valid.tasks
  if (jps.pressure.deviation > 0.4){
    jps.pressure.deivation.score <- 0
  } else {
    jps.pressure.deivation.score <- 1 - jps.pressure.deviation/0.4
  }
  
  sensation.score <- (apple.car.distance.score + bfs.left.smiley.distance.score + bfs.right.smiley.distance.score + no.error.time.score + jps.pressure.deivation.score)/5 
  scores <- cbind(scores, sensation.score, apple.car.distance.score, bfs.left.smiley.distance.score, bfs.right.smiley.distance.score, no.error.time.score, jps.pressure.deivation.score)
  
  ##--------- Strength related parameters -------------------------------------------------------------------------------------------------------------
  # Apple-Catch game: Success rate in tasks with  high ideal pressure (%)
  afs.high.pressure.tasks <- subset(afs.task.summary.df, pressureLevel != "leicht")
  afs.high.pressure.collected.apples <- nrow(afs.high.pressure.tasks[afs.high.pressure.tasks$appleIsCaught == "True",])
  afs.high.pressure.success.rate <- afs.high.pressure.collected.apples/nrow(afs.high.pressure.tasks)
  
  # Balloon-Flying game (Left):Success rate in tasks with high obstacles (%)
  bfs.left.high.pressure.tasks <- subset(bfs.left.task.summary.df, pressureLevel != "leicht")
  bfs.left.high.pressure.succeed.tasks <- nrow(bfs.left.high.pressure.tasks[bfs.left.high.pressure.tasks$taskIsCompleted == "True",])
  bfs.left.high.pressure.success.rate <- bfs.left.high.pressure.succeed.tasks/nrow(bfs.left.high.pressure.tasks)
  
  # Balloon-Flying game (right):Success rate in tasks with high obstacles (%)
  bfs.right.high.pressure.tasks <- subset(bfs.right.task.summary.df, pressureLevel != "leicht")
  bfs.right.high.pressure.succeed.tasks <- nrow(bfs.right.high.pressure.tasks[bfs.right.high.pressure.tasks$taskIsCompleted == "True",])
  bfs.right.high.pressure.success.rate <- bfs.right.high.pressure.succeed.tasks/nrow(bfs.right.high.pressure.tasks)
  
  # Cross-Pressure game: Success rate in tasks with  high ideal pressure (%)
  fbs.high.pressure.tasks <- subset(fbs.task.summary.df, idealPreLeftFoot == "middle" | idealPreRightFoot == "middle")
  fbs.high.pressure.succeed.tasks <- nrow(fbs.high.pressure.tasks[fbs.high.pressure.tasks$taskIsCompleted == "True",])
  fbs.high.pressure.success.rate <- fbs.high.pressure.succeed.tasks/nrow(fbs.high.pressure.tasks)
  
  # Island-Jump game: Success rate in tasks required high pressure (%)
  jps.high.pressure.tasks <- subset(jps.task.summary.df, idealPressure > 0.7)
  jps.high.pressure.succeed.tasks <- nrow(jps.high.pressure.tasks[jps.high.pressure.tasks$jumpedTo == "NextStage" | jps.high.pressure.tasks$jumpedTo == "Home",])
  jps.high.pressure.success.rate <- jps.high.pressure.succeed.tasks/nrow(jps.high.pressure.tasks)
  
  strength.score <- (afs.high.pressure.success.rate + bfs.left.high.pressure.success.rate + bfs.right.high.pressure.success.rate + fbs.high.pressure.success.rate + jps.high.pressure.success.rate)/5
  scores <- cbind(scores, strength.score, afs.high.pressure.success.rate, bfs.left.high.pressure.success.rate, bfs.right.high.pressure.success.rate, fbs.high.pressure.success.rate, jps.high.pressure.success.rate)
  
  ##--------- Endurance related parameters -------------------------------------------------------------------------------------------------------------
  # Apple-Catch game: Frequency outside catching area (n)
  afs.errors <- 0
  for (afs.index in 1:nrow(afs.task.summary.df)) {
    if (afs.task.summary.df$timeToIdealArea[afs.index] <= 0){
      afs.errors <- afs.errors + 2
    } else {
      afs.errors <- afs.errors + afs.task.summary.df$carMoveError[afs.index]
    }
  }
  if (afs.errors > 15){
    afs.no.errors.rate <- 0
  } else {
    afs.no.errors.rate <- (15-afs.errors)/15
  }
  
  # Cross-Pressure game: Time outside ideal pressure zone (s)
  no.error.time.sum <- 0
  for (fbs.index in 1:nrow(fbs.task.summary.df)) {
    if (fbs.task.summary.df$reactionTime[fbs.index] > 0 && fbs.task.summary.df$executionTime[fbs.index] > 0){
      no.error.time.sum <- no.error.time.sum + 4.5 - fbs.task.summary.df$errorTime[fbs.index] 
    }
  }
  no.error.time <- no.error.time.sum/nrow(fbs.task.summary.df)
  fbs.no.error.time.score <- no.error.time/4.5
  
  # Island-Jump game: Consecutive jumps without failures (n)
  no.interrupt.tasks <- 0
  max <- 0
  for (jps.index in 1: nrow(jps.task.summary.df)) {
    if (jps.task.summary.df$jumpedTo[jps.index] == "WaterPlane"){
      no.interrupt.tasks <- 0
    } else {
      no.interrupt.tasks <- no.interrupt.tasks + 1
    }
    if (no.interrupt.tasks > max)
    {
      max <- no.interrupt.tasks;
    }
  }
  jps.no.failure.score <- max/nrow(jps.task.summary.df)
  
  
  endurance.score <- (afs.no.errors.rate + fbs.no.error.time.score + jps.no.failure.score)/3
  scores <- cbind(scores, endurance.score, afs.no.errors.rate, fbs.no.error.time.score, jps.no.failure.score)
  
  ##--------- Balance related parameters -------------------------------------------------------------------------------------------------------------
  IEE.insole.max.range <- 1100
  
  if (is.null(calibration.df)){
    if (!is.null(orignial.game.score)){
      # library(XML)
      # # LOADING TRANSFORMED XML INTO R DATA FRAME
      # doc<-xmlParse(orignial.game.score)
      xmldf <- xmlToDataFrame(nodes = getNodeSet(orignial.game.score, "//GameResultEvaluator"))
      both.feet.standing.balance.score <- as.numeric(xmldf$BothFeetStandPreDeviationRate)
      single.foot.standing.balance.score <- as.numeric(xmldf$SingleFoottStandPreDeviationRate)
      balance.score <- as.numeric(xmldf$BalanceFinal)
      print(paste("WARNING: use recorded balance score from the Spielauswertung.xml by proband ->", test.id))
    } else if (!is.null(certificate.df)){
      both.feet.standing.balance.score <- NA
      single.foot.standing.balance.score <- NA
      balance.score <- as.numeric(certificate.df$Balancegefuehl[1]/100)
      print(paste("WARNING: use recorded balance score from the Result Certificate by proband ->", test.id))
    } else {
      both.feet.standing.balance.score <- NA
      single.foot.standing.balance.score <- NA
      balance.score <- NA
      print(paste("WARNING: unable to find data to calculate the balance score by proband ->", test.id))
    }
  } else {
    # Calibration: pressure difference between the left and right foot while standing on both feet
    both.feet.standing.df <- subset(calibration.df, calibration == "BALANCE_STANDING")
    left.cal.dev.rate <- abs(max(both.feet.standing.df$leftCalPre) - min(both.feet.standing.df$leftCalPre))/IEE.insole.max.range
    if (left.cal.dev.rate > 1){
      left.cal.dev.rate <- 1
    }
    
    left.mtk.dev.rate <- abs(max(both.feet.standing.df$leftMtkPre) - min(both.feet.standing.df$leftMtkPre))/IEE.insole.max.range
    if (left.mtk.dev.rate > 1){
      left.mtk.dev.rate <- 1
    }
    
    right.cal.dev.rate <- abs(max(both.feet.standing.df$rightCalPre) - min(both.feet.standing.df$rightCalPre))/IEE.insole.max.range
    if (right.cal.dev.rate > 1){
      right.cal.dev.rate <- 1
    }
    
    right.mtk.dev.rate <- abs(max(both.feet.standing.df$rightMtkPre) - min(both.feet.standing.df$rightMtkPre))/IEE.insole.max.range
    if (right.mtk.dev.rate > 1){
      right.mtk.dev.rate <- 1
    }
    
    both.feet.standing.pre.dev <- (left.cal.dev.rate + left.mtk.dev.rate + right.cal.dev.rate + right.mtk.dev.rate)/4
    both.feet.standing.balance.score <- 1 - both.feet.standing.pre.dev
    
    # Calibration: pressure difference between the left and right foot while standing on single foot
    left.foot.standing.df <- subset(calibration.df, calibration == "LEFT_FOOT_STANDING") 
    left.cal.dev.rate <- abs(max(left.foot.standing.df$leftCalPre) - min(left.foot.standing.df$leftCalPre))/IEE.insole.max.range
    if (left.cal.dev.rate > 1){
      left.cal.dev.rate <- 1
    }
    left.mtk.dev.rate <- abs(max(left.foot.standing.df$leftMtkPre) - min(left.foot.standing.df$leftMtkPre))/IEE.insole.max.range
    if (left.mtk.dev.rate > 1){
      left.mtk.dev.rate <- 1
    }
    
    right.foot.standing.df <- subset(calibration.df, calibration == "RIGHT_FOOT_STANDING") 
    right.cal.dev.rate <- abs(max(right.foot.standing.df$rightCalPre) - min(right.foot.standing.df$rightCalPre))/IEE.insole.max.range
    if (right.cal.dev.rate > 1){
      right.cal.dev.rate <- 1
    }
    right.mtk.dev.rate <- abs(max(right.foot.standing.df$rightMtkPre) - min(right.foot.standing.df$rightMtkPre))/IEE.insole.max.range
    if (right.mtk.dev.rate > 1){
      right.mtk.dev.rate <- 1
    }
    
    if (test.position=="Stand"){
      left.cal.standing.df <- subset(calibration.df, calibration == "LEFT_FOREFOOT_STANDING") 
      left.mtk.standing.df <- subset(calibration.df, calibration == "LEFT_HEEL_STANDING") 
      right.cal.standing.df <- subset(calibration.df, calibration == "RIGHT_FOREFOOT_STANDING") 
      right.mtk.standing.df <- subset(calibration.df, calibration == "RIGHT_HEEL_STANDING") 
      left.cal.dev.rate2 <- abs(max(left.cal.standing.df$leftCalPre) - min(left.cal.standing.df$leftCalPre))/IEE.insole.max.range
      if (left.cal.dev.rate2 > 1){
        left.cal.dev.rate2 <- 1
      }
      left.mtk.dev.rate2 <- abs(max(left.mtk.standing.df$leftMtkPre) - min(left.mtk.standing.df$leftMtkPre))/IEE.insole.max.range
      if (left.mtk.dev.rate2 > 1){
        left.mtk.dev.rate2 <- 1
      }
      right.cal.dev.rate2 <- abs(max(right.cal.standing.df$rightCalPre) - min(right.cal.standing.df$rightCalPre))/IEE.insole.max.range
      if (right.cal.dev.rate2 > 1){
        right.cal.dev.rate2 <- 1
      }
      right.mtk.dev.rate2 <- abs(max(right.mtk.standing.df$rightMtkPre) - min(right.mtk.standing.df$rightMtkPre))/IEE.insole.max.range
      if (right.mtk.dev.rate2 > 1){
        right.mtk.dev.rate2 <- 1
      }
      
      single.foot.standing.pre.dev <- (left.cal.dev.rate + left.mtk.dev.rate + right.cal.dev.rate + right.mtk.dev.rate+left.cal.dev.rate2 + left.mtk.dev.rate2 + right.cal.dev.rate2 + right.mtk.dev.rate2)/8
    } else {
      single.foot.standing.pre.dev <- (left.cal.dev.rate + left.mtk.dev.rate + right.cal.dev.rate + right.mtk.dev.rate)/4

    }
    single.foot.standing.balance.score <- 1 - single.foot.standing.pre.dev
    balance.score <- (both.feet.standing.balance.score + single.foot.standing.balance.score)/2
  }
  scores <- cbind(scores, balance.score, both.feet.standing.balance.score, single.foot.standing.balance.score)
  
  names(scores)[7:ncol(scores)] <- c("Skill", skill.score.names, "Reaction", reaction.score.names, "Sensation", sensation.score.names,
                                     "Strength", strength.score.names, "Endurance", endurance.score.names, "Balance", balance.score.names)
  return(scores)
}




#### Global-5: Global function to extract game features and radar scores from all data sets under the provided data path  -----------------------------------------####
## Input: 
#- dataset.path: the game data path, e.g., "C:/local_work_ming/study - gamification/IQ-Game Test Data/Neuro NCS Game Dataset - v2-2023-07-18"
#- output.path: the path that results need to be saved/exported, e.g., "C:/local_work_ming/workspaces/r_workspace/gamification_study_all_analysis_R_v2/NCS_cohort_2024_03_20/outcomes/game_data_preprocessing_v1"
#- dataset.end.index: how many game session data sets is set to extract features, if is missing, all available data sets will be included
## Output: 
#- A data frame providing the overview of the feature extraction process, e.g.,
# "Game features and radar scores have been successfully extracted from C:/local_work_ming/study - gamification/IQ-Game Test Data/Neuro NCS Game Dataset - v2-2023-07-18 and exported to the following folder:"
# [1] "C:/local_work_ming/workspaces/r_workspace/gamification_study_all_analysis_R_v2/NCS_cohort_2024_03_20/outcomes/game_data_preprocessing_v1"
# [1] " ---------------- Overview of the feature extraction ----------"
# Overall AC BFL BFR CP IJ  CAL REA RADAR
# 1       3  3   3   3  3  3 1034   3     3
# Done adjust the balance score calculation according to the playing position !!!
# TODO now only data sets with all four games are possible to extract radar scores using this function!!
###------ Created on 2024-03-27
#- ------------------------------------------------------------------------------------------------------------------------------
Extract.IQGame.Features <- function(dataset.path, subfolder.included=F, output.path, dataset.start.index, dataset.end.index){
  ## probands with two IDs: merge the first ID dataset to the second one and delete the first ID
  exclude.repeated.ID.df <- data.frame(FirstId=c("P039", "P040", "P045", "P046", "P070", "P078", "P079", "P091", "P103",  "P291", "P298", "P292", "P133", "P219", "P256", "P259"),
                                       SecondId=c("P255", "P254", "P321", "P320", "P309", "P314", "P238", "P560", "P234", "P107", "P114", "P116", "P281", "P269", "P290", "P297"))
  Remove.Repeated.ID.enabled <- T ## remove the repeated probandId?
  
  if (!file.exists(dataset.path)){
    print(paste("Error: invalid data path:", dataset.path))
    return()
  }
  
  dataset.folders <- list.files(dataset.path)
  if (!length(dataset.folders)>0){
    print(paste("Warning: no data was found under the path:", dataset.path))
    return()
  }
  
  if (subfolder.included){
    print("!!! --- Game Data of Subfolders is been scanned as well !!!!!!!! ")
    adj.dataset.paths <- c()
    dataset.folders.for.ID.generation <- c()
    for(folder in dataset.folders){
      if (!grepl("IQGame", folder, fixed = T)){
        sub_folders <- list.files(paste(dataset.path, folder, sep = "/"))
        if (length(sub_folders)>0){
          for(sub_folder in sub_folders){
            if (!grepl("IQGame", sub_folder, fixed = T)){
              print(paste("No IQ-Game data was found even under subfolder:", paste(dataset.path, folder, sub_folder, sep = "/")))
            } else {
              adj.dataset.paths <- c(adj.dataset.paths, paste(folder, sub_folder, sep = "/"))
              dataset.folders.for.ID.generation <- c(dataset.folders.for.ID.generation, sub_folder)
            }
          }
        }
      } else {
        adj.dataset.paths <- c(adj.dataset.paths, folder)
        dataset.folders.for.ID.generation <- c(dataset.folders.for.ID.generation, folder)
      }
    }
    dataset.folders <- adj.dataset.paths
  } else {
    if (length(dataset.folders[!grepl("IQGame", dataset.folders)])>0){
      dataset.folders <- dataset.folders[grepl("IQGame", dataset.folders)]
      print(paste("Warning: exclude data set with a folder name without IQGame", dataset.folders[!grepl("IQGame", dataset.folders)]))
    }
    dataset.folders.for.ID.generation <- dataset.folders
  }
  
  dataset.folder.paths <- paste(dataset.path, dataset.folders, sep = "/")
  print(paste("Total", length(dataset.folder.paths), "of game datasets was found under the path", dataset.path))
  
  if (length(dataset.folders.for.ID.generation)!=length(dataset.folders)){
    print(paste("Error: unequal numbers of foldler pathes and ID array:",length(dataset.folders.for.ID.generation), "out of", length(dataset.folders)))
    return()
  }
  
  feature.extraction.report <- data.frame()
  afs.features.all <- data.frame()
  bfs.l.features.all <- data.frame()
  bfs.r.features.all <- data.frame()
  fbs.features.all <- data.frame()
  jps.features.all <- data.frame()
  cal.features.all <- data.frame()
  rea.features.all <- data.frame()
  radar.scores <- data.frame()
  
  radar.score.df <- data.frame()
  skill.score.names <- c("Skill.AC", "Skill.BFL", "Skill.BFR", "Skill.CP", "Skill.IJ")
  reaction.score.names <- c("Reaction.Finger", "Reaction.AC1", "Reaction.AC2", "Reaction.CP")
  sensation.score.names <- c("Sensation.AC", "Sensation.BFL", "Sensation.BFR", "Sensation.CP", "Sensation.IJ")
  strength.score.names <- c("Strength.AC", "Strength.BFL", "Strength.BFR", "Strength.CP", "Strength.IJ")
  endurance.score.names <- c("Endurance.AC", "Endurance.CP", "Endurance.IJ")
  balance.score.names <- c("Balance.Two.Feet", "Balance.One.Foot")
  
  if (missing(dataset.end.index)||dataset.end.index>length(dataset.folders)){
    dataset.end.index <- length(dataset.folders)
  }
  
  if (missing(dataset.start.index)){
    dataset.start.index <- 1
  }
  
  #for(dataset.index in 1: length(dataset.folder.paths)){
  for(dataset.index in dataset.start.index: dataset.end.index){
    test.folder.name <- dataset.folders.for.ID.generation[dataset.index]
    game.data.path <- dataset.folder.paths[dataset.index]
    print(" --------------- found dataset: ------------------------ ")
    
    # 查找子字符串 "IQGame" 的起始位置
    start_position <- regexpr("IQGame", test.folder.name)
    # 计算 IQGame 之前的字符数, 起始位置减1，因起始位置从1开始
    num_characters_before_IQGame <- start_position - 1
    
    proband.id <- substring(test.folder.name, 1 , (num_characters_before_IQGame-14))
    test.id <- substring(test.folder.name, 1, num_characters_before_IQGame)
    
    ##TODO optimize the sit-stand checking function
    test.position <- "Sit"
    if(grepl("standing", game.data.path, fixed = T)) {
      test.position <- "Stand"
    } 
    
    timestamp <- as.POSIXct(substring(test.folder.name, (num_characters_before_IQGame-13), (num_characters_before_IQGame-1)), format= "D%d%m%yT%H%M%S", tz="UTC")
    date.str <- as.Date(timestamp)
    time.str <- substr(timestamp, 12, 19)
    print(paste("Proband: ", proband.id, " TestID: ", test.id))
    
    if (proband.id %in% exclude.repeated.ID.df$FirstId && Remove.Repeated.ID.enabled){
      original.id <- proband.id
      proband.id <- exclude.repeated.ID.df[exclude.repeated.ID.df$FirstId==original.id, "SecondId"]
      test.id <- gsub(original.id, proband.id, test.id)
    } else {
      original.id <- ""
    }
    per.test.report <- data.frame(ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                                  Calibration="", Reaction="", AC="", BFL="", BFR="", CP="", IJ="", Radar="")
    
    # check saved games from one test session
    test.file.names <- list.files(path=game.data.path)
    output <- cbind(test.folder.name, test.id, proband.id, as.character(timestamp), as.character(date.str))
    
    ### ---- extract apple game features ----------------------------------------------------------------------------------------------
    if ("AFS-Sd.csv" %in% test.file.names && "AFS-Zf.csv" %in% test.file.names && "AFS-Ad.csv" %in% test.file.names){
      ## try to extract apple game features
      # related file name
      afs.game.setting.file <- paste(game.data.path, "AFS-Sd.csv", sep = "/")
      afs.task.summary.file <- paste(game.data.path, "AFS-Zf.csv", sep = "/")
      afs.frame.records.file <- paste(game.data.path, "AFS-Ad.csv", sep = "/")
      afs.table.game.setting <- read.csv(file=afs.game.setting.file, header=TRUE, sep=',')
      
      if (!is.null(afs.table.game.setting) && afs.table.game.setting$version[1] =="middleV"){
        ## get calibration values
        afs.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                              CalLeftMtkMin=afs.table.game.setting$leftMtkMinPre[1], CalLeftMtkMax=afs.table.game.setting$leftMtkMaxPre[1], 
                              CalLeftCalMin=afs.table.game.setting$leftCalMinPre[1], CalLeftCalMax=afs.table.game.setting$leftCalMaxPre[1], 
                              CalRightMtkMin=afs.table.game.setting$rightMtkMinPre[1], CalRightMtkMax=afs.table.game.setting$rightMtkMaxPre[1], 
                              CalRightCalMin=afs.table.game.setting$rightCalMinPre[1], CalRightCalMax=afs.table.game.setting$rightCalMaxPre[1], 
                              TaskCount=afs.table.game.setting$totalTasks[1])
        ## get game features
        afs.features.df <- Get.AC.Game.Fetures.V1(afs.game.setting.file, afs.task.summary.file, afs.frame.records.file)
        ## merge them together
        afs.features.df <- cbind(afs.df, afs.features.df) 
        afs.features.all <- rbind(afs.features.all, afs.features.df)
        ## record the feature extraction result
        per.test.report$AC="x"
      }
    }
    
    
    ### ---- extract color game features ----------------------------------------------------------------------------------------------
    if ("FBS-Sd.csv" %in% test.file.names && "FBS-Zf.csv" %in% test.file.names && "FBS-Ad.csv" %in% test.file.names){
      ## try to extract color game features
      # related file name
      fbs.game.setting.file <- paste(game.data.path, "FBS-Sd.csv", sep = "/")
      fbs.task.summary.file <- paste(game.data.path, "FBS-Zf.csv", sep = "/")
      fbs.frame.records.file <- paste(game.data.path, "FBS-Ad.csv", sep = "/")
      fbs.table.game.setting <- read.csv(file=fbs.game.setting.file, header=TRUE, sep=',')
      
      if (!is.null(fbs.table.game.setting) && fbs.table.game.setting$version[1] =="middleV"){
        ## get calibration values
        fbs.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                              CalLeftMtkMin=fbs.table.game.setting$leftMtkMinPre[1], CalLeftMtkMax=fbs.table.game.setting$leftMtkMaxPre[1], 
                              CalLeftCalMin=fbs.table.game.setting$leftCalMinPre[1], CalLeftCalMax=fbs.table.game.setting$leftCalMaxPre[1], 
                              CalRightMtkMin=fbs.table.game.setting$rightMtkMinPre[1], CalRightMtkMax=fbs.table.game.setting$rightMtkMaxPre[1], 
                              CalRightCalMin=fbs.table.game.setting$rightCalMinPre[1], CalRightCalMax=fbs.table.game.setting$rightCalMaxPre[1], 
                              TaskCount=fbs.table.game.setting$totalTasks[1])
        ## get game features
        fbs.features.df <- Get.CP.Game.Fetures.V1(fbs.game.setting.file, fbs.task.summary.file, fbs.frame.records.file)
        ## merge them together
        fbs.features.df <- cbind(fbs.df, fbs.features.df) 
        fbs.features.all <- rbind(fbs.features.all, fbs.features.df)
        ## record the feature extraction result
        per.test.report$CP="x"
      }
    }
    
    ### ---- extract Jump game features ----------------------------------------------------------------------------------------------
    if ("JUMP-Sd.csv" %in% test.file.names && "JUMP-Zf.csv" %in% test.file.names && "JUMP-Ad.csv" %in% test.file.names){
      ## try to extract jump game features
      # related file name
      jps.game.setting.file <- paste(game.data.path, "JUMP-Sd.csv", sep = "/")
      jps.task.summary.file <- paste(game.data.path, "JUMP-Zf.csv", sep = "/")
      jps.frame.records.file <- paste(game.data.path, "JUMP-Ad.csv", sep = "/")
      jps.table.game.setting <- read.csv(file=jps.game.setting.file, header=TRUE, sep=',')
      
      if (!is.null(jps.table.game.setting) && jps.table.game.setting$version[1] =="middleV"){
        ## get calibration values
        jps.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                              CalLeftMtkMin=jps.table.game.setting$leftMtkMinPre[1], CalLeftMtkMax=jps.table.game.setting$leftMtkMaxPre[1], 
                              CalLeftCalMin=jps.table.game.setting$leftCalMinPre[1], CalLeftCalMax=jps.table.game.setting$leftCalMaxPre[1], 
                              CalRightMtkMin=jps.table.game.setting$rightMtkMinPre[1], CalRightMtkMax=jps.table.game.setting$rightMtkMaxPre[1], 
                              CalRightCalMin=jps.table.game.setting$rightCalMinPre[1], CalRightCalMax=jps.table.game.setting$rightCalMaxPre[1], 
                              TaskCount=jps.table.game.setting$totalTasks[1])
        ## get game features
        jps.features.df <- Get.IJ.Game.Fetures.V1(jps.game.setting.file, jps.task.summary.file, jps.frame.records.file)
        ## merge them together
        jps.features.df <- cbind(jps.df, jps.features.df) 
        jps.features.all <- rbind(jps.features.all, jps.features.df)
        ## record the feature extraction result
        per.test.report$IJ="x"
      }
    }
    
    ### ---- extract Balloon game left features ----------------------------------------------------------------------------------------------
    if ("BalloonGameSettingLM.csv" %in% test.file.names && "BalloonGameTaskSummariesLM.csv" %in% test.file.names && "BalloonGameFrameRecordsLM.csv" %in% test.file.names){
      # related file name
      bfs.l.game.setting.file <- paste(game.data.path, "BalloonGameSettingLM.csv", sep = "/")
      bfs.l.task.summary.file <- paste(game.data.path, "BalloonGameTaskSummariesLM.csv", sep = "/")
      bfs.l.frame.records.file <- paste(game.data.path, "BalloonGameFrameRecordsLM.csv", sep = "/")
      bfs.l.table.game.setting <- read.csv(file=bfs.l.game.setting.file, header=TRUE, sep=',')
      
      if (!is.null(bfs.l.table.game.setting) && bfs.l.table.game.setting$version[1] =="middleV"){
        ## get calibration values
        bfs.l.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                                CalLeftMtkMin=bfs.l.table.game.setting$leftMtkMinPre[1], CalLeftMtkMax=bfs.l.table.game.setting$leftMtkMaxPre[1], 
                                CalLeftCalMin=bfs.l.table.game.setting$leftCalMinPre[1], CalLeftCalMax=bfs.l.table.game.setting$leftCalMaxPre[1], 
                                CalRightMtkMin=bfs.l.table.game.setting$rightMtkMinPre[1], CalRightMtkMax=bfs.l.table.game.setting$rightMtkMaxPre[1], 
                                CalRightCalMin=bfs.l.table.game.setting$rightCalMinPre[1], CalRightCalMax=bfs.l.table.game.setting$rightCalMaxPre[1], 
                                TaskCount=bfs.l.table.game.setting$totalTasks[1])
        ## get game features
        bfs.l.features.df <- Get.BF.Game.Fetures.V1("L", bfs.l.game.setting.file, bfs.l.task.summary.file, bfs.l.frame.records.file)
        ## merge them together
        bfs.l.features.df <- cbind(bfs.l.df, bfs.l.features.df) 
        bfs.l.features.all <- rbind(bfs.l.features.all, bfs.l.features.df)
        ## record the feature extraction result
        per.test.report$BFL="x"
      }
    }
    
    ### ---- extract Balloon game RIGHT features ----------------------------------------------------------------------------------------------
    if ("BalloonGameSettingRM.csv" %in% test.file.names && "BalloonGameTaskSummariesRM.csv" %in% test.file.names && "BalloonGameFrameRecordsRM.csv" %in% test.file.names){
      # related file name
      bfs.r.game.setting.file <- paste(game.data.path, "BalloonGameSettingRM.csv", sep = "/")
      bfs.r.task.summary.file <- paste(game.data.path, "BalloonGameTaskSummariesRM.csv", sep = "/")
      bfs.r.frame.records.file <- paste(game.data.path, "BalloonGameFrameRecordsRM.csv", sep = "/")
      bfs.r.table.game.setting <- read.csv(file=bfs.r.game.setting.file, header=TRUE, sep=',')
      
      if (!is.null(bfs.r.table.game.setting) && bfs.r.table.game.setting$version[1] =="middleV"){
        ## get calibration values
        bfs.r.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str,
                                CalLeftMtkMin=bfs.r.table.game.setting$leftMtkMinPre[1], CalLeftMtkMax=bfs.r.table.game.setting$leftMtkMaxPre[1], 
                                CalLeftCalMin=bfs.r.table.game.setting$leftCalMinPre[1], CalLeftCalMax=bfs.r.table.game.setting$leftCalMaxPre[1], 
                                CalRightMtkMin=bfs.r.table.game.setting$rightMtkMinPre[1], CalRightMtkMax=bfs.r.table.game.setting$rightMtkMaxPre[1], 
                                CalRightCalMin=bfs.r.table.game.setting$rightCalMinPre[1], CalRightCalMax=bfs.r.table.game.setting$rightCalMaxPre[1], 
                                TaskCount=bfs.r.table.game.setting$totalTasks[1])
        ## get game features
        bfs.r.features.df <- Get.BF.Game.Fetures.V1("R", bfs.r.game.setting.file, bfs.r.task.summary.file, bfs.r.frame.records.file)
        ## merge them together
        bfs.r.features.df <- cbind(bfs.r.df, bfs.r.features.df) 
        bfs.r.features.all <- rbind(bfs.r.features.all, bfs.r.features.df)
        ## record the feature extraction result
        per.test.report$BFR="x"
      }
    }
    
    ### ---- extract calibration features ----------------------------------------------------------------------------------------------
    if ("Calibrations.csv" %in% test.file.names){
      calibration.file <- paste(game.data.path, "Calibrations.csv", sep = "/")
      calibration.records <- read.csv(file=calibration.file, header=TRUE, sep=',')
      names(calibration.records)[1] <- "timestamp"
      cal.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str)
      cal.features.all <- rbind(cal.features.all, cbind(cal.df, calibration.records))
      per.test.report$Calibration="x"
    }
    
    ### ---- extract reaction features ----------------------------------------------------------------------------------------------
    reaction1.file <- paste(game.data.path, "Reactions1.csv", sep = "/")
    reaction2.file <- paste(game.data.path, "Reactions2.csv", sep = "/")
    if (file.exists(reaction2.file)){
      reaction.df <- read.csv(file=reaction2.file, header=TRUE, sep=',')
      #print(paste("WARNING: Use the second reaction test data by proband -> P", test.id))
    } else if (file.exists(reaction1.file)){
      reaction.df <- read.csv(file=reaction1.file, header=TRUE, sep=',')
      #print(paste("WARNING: Use the first reaction test data by proband -> P", test.id))
    } else {
      reaction.df <- NULL
      print(paste("WARNING: no Reaction data was found for proband -> P", test.id))
    }
    if (!is.null(reaction.df)){
      per.test.report$Reaction="x"
      rea.df <- data.frame( ProbandId=proband.id, OriginalProbandId=original.id, TestId=test.id, TestPosition=test.position, TestDate=date.str, TestTime=time.str)
      rea.features.all <- rbind(rea.features.all, cbind(rea.df, reaction.df[, -1]))
    } 
    
    ## extract radar scores 
    per.test.radar.scores <- GET.Radar.Scores.Func(single.data.set.path = game.data.path, test.folder.name)
    if (!is.null(per.test.radar.scores)&&nrow(per.test.radar.scores)>0){
      radar.scores <- rbind(radar.scores, per.test.radar.scores)
      per.test.report$Radar="x"
    }
    
    ## update the report
    feature.extraction.report <- rbind(feature.extraction.report, per.test.report)
  }
  
  ## add session no to feature tables
  afs.features.all <- Add.Session.No.Func(afs.features.all)
  fbs.features.all <- Add.Session.No.Func(fbs.features.all)
  jps.features.all <- Add.Session.No.Func(jps.features.all)
  bfs.l.features.all <- Add.Session.No.Func(bfs.l.features.all)
  bfs.r.features.all <- Add.Session.No.Func(bfs.r.features.all)
  cal.features.all <- Add.Session.No.Func(cal.features.all)
  rea.features.all <- Add.Session.No.Func(rea.features.all)
  feature.extraction.report <- Add.Session.No.Func(feature.extraction.report)
  radar.scores <- Add.Session.No.Func(radar.scores)
  
  ## output data
  write.csv(afs.features.all, paste(output.path, "AC_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(fbs.features.all, paste(output.path, "CP_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(jps.features.all, paste(output.path, "IJ_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(bfs.l.features.all, paste(output.path, "BFL_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(bfs.r.features.all, paste(output.path, "BFR_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(cal.features.all, paste(output.path, "CAL_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(rea.features.all, paste(output.path, "REA_features.csv",  sep = "/"), row.names = FALSE)
  write.csv(radar.scores, paste(output.path, "Radar_scores.csv",  sep = "/"), row.names = FALSE)
  write.xlsx(feature.extraction.report, 
             file =  paste(output.path, "Feature_Extraction_Report.xlsx",  sep = "/"),
             sheetName = "Summary", append = F, row.names = FALSE)
  print("                                                  ")
  print(" ------------------------------------------------------------  ")
  print(paste("Game features and radar scores have been successfully extracted from", dataset.path, "and exported to the following folder:"))
  print(output.path)
  
  if (is.null(cal.features.all)||is.null(rea.features.all)){
    if (is.null(radar.scores)){
      report.df <- data.frame(Overall=dataset.end.index, AC=nrow(afs.features.all), BFL=nrow(bfs.l.features.all), 
                              BFR=nrow(bfs.r.features.all), CP=nrow(fbs.features.all), IJ=nrow(jps.features.all))   
    } else {
      report.df <- data.frame(Overall=dataset.end.index, AC=nrow(afs.features.all), BFL=nrow(bfs.l.features.all), 
                              BFR=nrow(bfs.r.features.all), CP=nrow(fbs.features.all), IJ=nrow(jps.features.all), 
                              RADAR=nrow(radar.scores))  
    } 
  } else {
    report.df <- data.frame(Overall=dataset.end.index, AC=nrow(afs.features.all), BFL=nrow(bfs.l.features.all), 
                            BFR=nrow(bfs.r.features.all), CP=nrow(fbs.features.all), IJ=nrow(jps.features.all), 
                            CAL=nrow(cal.features.all), REA=nrow(rea.features.all), RADAR=nrow(radar.scores))    
  }
  print(" ---------------- Overview of the feature extraction ----------")
  print(report.df)
}




###### -/-/-  Section 2: Apple-Catch (AC) Game Feature Extraction Functions -------------------------------------- ######

#### AC-1: Private function to extract features from the Apple-Catch (AC) game data set by involving more pressure-related features --####
## Input: 
#- table.game.setting: a data table including game setting, normally should be one row
#- table.task.summary: a data table including game task summary, normally contains 14 rows indicating 14 game tasks
#- table.frame.records: a data table including frame records, each row contains a recording of sensor data during the game session
## Output: 
#- features.table: a data table with multiple rows including different game feature values
get.AC.game.task.fetures.v1 <- function(table.game.setting, table.task.summary, table.frame.records ){
  # prepare the data, i.e. normalize the pressures, timeStamp...
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  table.frame.records$leftMtkPre <- table.frame.records$leftMtkPre/4096
  table.frame.records$rightMtkPre <- table.frame.records$rightMtkPre/4096
  table.frame.records$leftCalPre <- table.frame.records$leftCalPre/4096
  table.frame.records$rightCalPre <- table.frame.records$rightCalPre/4096
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # build the features.table
  selected.vars <- c("taskId","appleIsCaught", "pressureLevel",  "timeForReaction", "timeToIdealArea", "timeInIdealArea", "timeUnderIdealArea", "timeOverIdealArea",  "carMoveError")
  features.table <- subset(table.task.summary , select = selected.vars)
  features.table$taskId <- 1: nrow(features.table )
  
  features.table$error.time <- features.table$timeUnderIdealArea + features.table$timeOverIdealArea
  
  # calculate the final horizontal distance between the car and the apple
  features.table$final.distance <- abs(table.task.summary$applePositionX - table.task.summary$endPositionCar) 
  
  # edit the column names of the feature table
  names(features.table) <- c("mission","appleCollected", "preLevel", "reactionTime", "anticipationTime", "inIdealAreaTime", "timeUnderIdealArea", "timeOverIdealArea",
                             "carMoveError", "errorTime", "finalDistance")
  
  # check failed tasks and add values to "reactionTime" and "anticipationTime" to replace 0
  max.allowed.time <- max(table.task.summary$maxAllowedTimeAppleFalls)
  for (n.task in 1:nrow(features.table)) {
    if (features.table$appleCollected[n.task]=="False"&& features.table$reactionTime[n.task]==0){
      #print(features.table)
      features.table$reactionTime[n.task] <- max.allowed.time
      print(paste("Set the reaction time of failed task", n.task, "to max. allowed time:", max.allowed.time))
    }
    if (features.table$appleCollected[n.task]=="False"&& features.table$anticipationTime[n.task]==0){
      features.table$anticipationTime[n.task] <- max.allowed.time
      print(paste("Set the anticipation time of failed task", n.task, "to max. allowed time:", max.allowed.time))
    }
    if (features.table$appleCollected[n.task]=="False"&& features.table$timeUnderIdealArea[n.task]==0){
      features.table$timeUnderIdealArea[n.task] <- max.allowed.time
      print(paste("Set the timeUnderIdealArea of failed task", n.task, "to max. allowed time:", max.allowed.time))
    }
    if (features.table$appleCollected[n.task]=="False"&& features.table$timeOverIdealArea[n.task]==0){
      features.table$timeOverIdealArea[n.task] <- max.allowed.time
      print(paste("Set the timeOverIdealArea of failed task", n.task, "to max. allowed time:", max.allowed.time))
    }
  }
  
  # combine pressures of the left and right foot together according to the apple side
  pre.values <- c()
  if ("Preparation"%in% table.frame.records$taskId){
    table.frame.records <- subset(table.frame.records, taskId!="Preparation")
  }
  for (taskNo in 1: nrow(table.task.summary)) {
    task.id <- table.task.summary[taskNo, "taskId"]
    task.frame.records <- subset(table.frame.records, taskId==task.id)
    task.summary <- subset(table.task.summary, taskId == task.id)
    task.side <- task.summary[1, "footSide"]
    task.side <- as.character(task.side)
    if (task.side== "RIGHT"||task.side== "rechts"){
      pre.values <- c(pre.values, task.frame.records$rightMtkPre)
    } else if (task.side== "LEFT"||task.side== "links"){
      pre.values <- c(pre.values, task.frame.records$leftMtkPre)
    } else {
      print(paste("Error: invalid task side ", task.side))
    }
  }
  table.frame.records$pre <- pre.values
  
  # clean up the frame records by removing frames of reset phase ....
  reduced.task.frame.records <- c()
  for (taskNo in 1: nrow(table.task.summary)) {
    task.id <- table.task.summary[taskNo, "taskId"]
    task.frame.records <- subset(table.frame.records, taskId==task.id)
    task.frame.records$timeStamp <- task.frame.records$timeStamp - task.frame.records$timeStamp[1]
    task.frame.records <- subset(task.frame.records, timeStamp<4.5)
    #task.frame.records$timeStamp <- task.frame.records$timeStamp + 6*(taskNo-1)
    if (length(reduced.task.frame.records)==0){
      reduced.task.frame.records <- task.frame.records
    } else {
      reduced.task.frame.records <- rbind(reduced.task.frame.records, task.frame.records)
    }
  }
  
  
  for (taskNo in 1: nrow(table.task.summary)) {
    task.id <- table.task.summary[taskNo, "taskId"]
    task.frame.records <- subset(reduced.task.frame.records, taskId==task.id)
    task.pre.records <- task.frame.records$pre
    task.pre.differences <- diff(task.pre.records)
    task.pre.gradients <- c(0, diff(task.frame.records$pre))/c(1, diff(task.frame.records$timeStamp))
    library(pracma) # library for integrate 
    task.pre.integrals <- trapz(task.frame.records$timeStamp, task.frame.records$pre) # single value
    
    # summation of pressure values 
    task.pre.sum <- sum(task.pre.records)
    task.pre.max <- max(task.pre.records)
    task.pre.min <- min(task.pre.records)
    task.pre.sd <- sd(task.pre.records)
    task.pre.mean <- mean(task.pre.records)
    
    task.pre.diff.sum <- sum(task.pre.differences)
    task.pre.diff.max <- max(task.pre.differences)
    task.pre.diff.min <- min(task.pre.differences)
    task.pre.diff.sd <- sd(task.pre.differences)
    task.pre.diff.mean <- mean(task.pre.differences)
    
    task.pre.grad.sum.abs <- sum(abs(task.pre.gradients))
    task.pre.grad.sum <- sum(task.pre.gradients)
    task.pre.grad.max <- max(task.pre.gradients)
    task.pre.grad.min <- min(task.pre.gradients)
    task.pre.grad.sd <- sd(task.pre.gradients)
    task.pre.grad.mean <- mean(task.pre.gradients)
    
    features.table[taskNo, "preSum"] <- task.pre.sum
    features.table[taskNo, "preMax"] <- task.pre.max
    features.table[taskNo, "preMin"] <- task.pre.min
    features.table[taskNo, "preSd"] <- task.pre.sd
    features.table[taskNo, "preMean"] <- task.pre.mean
    
    features.table[taskNo, "preDiffSum"] <- task.pre.diff.sum
    features.table[taskNo, "preDiffMax"] <- task.pre.diff.max
    features.table[taskNo, "preDiffMin"] <- task.pre.diff.min
    features.table[taskNo, "preDiffSd"] <- task.pre.diff.sd
    features.table[taskNo, "preDiffMean"] <- task.pre.diff.mean
    
    features.table[taskNo, "preGradAbsSum"] <- task.pre.grad.sum.abs
    features.table[taskNo, "preGradSum"] <- task.pre.grad.sum
    features.table[taskNo, "preGradMax"] <- task.pre.grad.max
    features.table[taskNo, "preGradMin"] <- task.pre.grad.min
    features.table[taskNo, "preGradSd"] <- task.pre.grad.sd
    features.table[taskNo, "preGradMean"] <- task.pre.grad.mean
    
    features.table[taskNo, "preIntegrals"] <- task.pre.integrals
    
    ## convert appleCollected to a numeric variable
    if (features.table$appleCollected[taskNo]=="False"){
      features.table$appleCollected[taskNo] <- 0
    } else {
      features.table$appleCollected[taskNo] <- 1
    }
  }  
  
  features.table$appleCollected <- as.numeric(features.table$appleCollected)
  
  # limit the significant digitals unitively
  is.num <- sapply(features.table, is.numeric)
  features.table[is.num] <- lapply(features.table[is.num], round, 3)
  
  # # edit the column names of the feature table
  # names(features.table) <- c("mission","appleCollected", "preLevel", "reactionTime", "anticipationTime", "inIdealAreaTime", "timeUnderIdealArea", "timeOverIdealArea",
  #                            "carMoveError", "errorTime", "finalDistance", "preGra")
  
  #print(features.table)
  return(features.table)
}


#### AC-2: Private function to extract features from the Apple-Catch (AC) game task combinations --####
## Input: 
#- group.features.matrix: a data table with multiple rows including different game feature values
#- task.group.name: name of the task combination, e.g., "TC1"
#- features.names: names of features extracted from each game task, e.g., "appleCollected", "reactionTime", etc.
## Output: 
#- task.group.features.row: a data table with only one row including extracted feature values from different task combinations
get.AC.game.task.combination.fetures.v1 <- function(group.features.matrix, task.group.name, features.names){
  group.feature.names <- c()
  task.group.features.row <- c()
  for (feature.name in features.names) {
    group.feature.sum.name <- paste(feature.name, "Sum", task.group.name, sep = "")
    group.feature.sum.value <- sum(group.features.matrix[, feature.name])
    
    group.feature.mean.name <- paste(feature.name, "Mean", task.group.name,  sep = "")
    group.feature.mean.value <- mean(group.features.matrix[, feature.name])
    
    group.feature.sd.name <- paste(feature.name, "Sd", task.group.name, sep = "")
    group.feature.sd.value <- sd(group.features.matrix[, feature.name])
    
    group.feature.names <- c(group.feature.names, group.feature.sum.name, group.feature.mean.name, group.feature.sd.name)
    group.feature.df <- data.frame(group.feature.sum.value, group.feature.mean.value, group.feature.sd.value)
    
    if (length(task.group.features.row) == 0){
      task.group.features.row <- group.feature.df
    } else {
      task.group.features.row <- cbind(task.group.features.row, group.feature.df)
    }
  }
  names(task.group.features.row) <- group.feature.names
  
  return(task.group.features.row)
}


#### AC-3: Public/Main function to extract features from the Apple-Catch (AC) game data set --####
## Input: 
#- game.setting.path: the path string where the game setting table was saved
#- task.summary.path: the path string where the task summary table was saved
#- frame.record.path: the path string where the frame record table was saved
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: ACL or ACR
Get.AC.Game.Fetures.V1 <- function(game.setting.path, task.summary.path, frame.record.path){  
  #check.wd()
  
  ## check where the file exists?
  if (!file.exists(game.setting.path)){
    print(paste(game.setting.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(task.summary.path)){
    print(paste(task.summary.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(frame.record.path)){
    print(paste(frame.record.path, "  is missing ..."))
    return()
  }
  
  ## read the CSV files
  table.game.setting <- read.csv(file=game.setting.path, header=TRUE, sep=',')
  table.task.summary <- read.csv(file=task.summary.path, header=TRUE, sep=',')
  table.frame.records <- read.csv(file=frame.record.path, header=TRUE, sep=',')
  
  ## rename the columns
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  ## normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  ## check where the dataframe is empty
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, invalid input data for the function [Get.AC.Game.Fetures.V1] ...")
    return()
  }
  if (nrow(table.game.setting)==0 || nrow(table.task.summary)==0 || nrow(table.frame.records)==0){
    print("Error, empty input data for the function [Get.AC.Game.Fetures.V1] ...")
    return()
  }
  
  ## function gets more pressure-related feature per task
  features.matrix <- get.AC.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  ## features extracted by the new function: get.AC.game.task.fetures.v1(), activated on 23.03.2021
  group.features.names <- c("appleCollected", "reactionTime",  "anticipationTime", "inIdealAreaTime", "timeUnderIdealArea", "timeOverIdealArea", "carMoveError", "errorTime", "finalDistance", 
                            "preSum", "preMax", "preMin", "preSd", "preMean", 
                            "preDiffSum", "preDiffMax", "preDiffMin", "preDiffSd", "preDiffMean",
                            "preGradAbsSum", "preGradSum", "preGradMax", "preGradMin", "preGradSd", "preGradMean", 
                            "preIntegrals")
  
  ## task combination 1 of the left foot with apples on the left side
  left.foot.TC1 <- subset(features.matrix, mission == 1|mission==3 | mission==5|mission==7|mission==9|mission==11|mission==13)
  
  ## task combination 2, 3, 4 of the left foot with apples on the left side and a low/middle/high level ideal pressure
  left.foot.TC2 <- subset(features.matrix, mission == 1|mission==7 )
  left.foot.TC3 <- subset(features.matrix, mission==3|mission==9|mission==13)
  left.foot.TC4 <- subset(features.matrix, mission==5|mission==11 )
  
  ## task combination 5, 6 of the left foot with apples on the left side and a low/middle/high position
  left.foot.TC5 <- subset(features.matrix, mission==1|mission==3|mission==5)
  left.foot.TC6 <- subset(features.matrix, mission==7|mission==9|mission==11)
  
  group.features.row.left <- get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names)
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC4,  task.group.name = "TC4", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC5,  task.group.name = "TC5", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC6,  task.group.name = "TC6", features.names = group.features.names))
  
  features.row.left <- convert.feature.in.row(subset(left.foot.TC1, select= -c(mission, preLevel)))
  names(features.row.left) <- paste("ACL", names(features.row.left), sep = "")
  names(group.features.row.left) <- paste("ACL", names(group.features.row.left), sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  #names(all.features.row.left)
  
  
  # task combination 1 of the right foot with apples on the right side
  right.foot.TC1 <- subset(features.matrix, mission == 2|mission==4 | mission==6|mission==8|mission==10|mission==12|mission==14)
  
  # task combination 2, 3, 4 of the right foot with apples on the right side and a low/middle/high level ideal pressure
  right.foot.TC2 <- subset(features.matrix, mission == 2|mission==8 )
  right.foot.TC3 <- subset(features.matrix, mission==4|mission==10|mission==14)
  right.foot.TC4 <- subset(features.matrix, mission==6|mission==12 )
  
  # task combination 5, 6 of the right foot with apples on the right side and a low/middle/high position
  right.foot.TC5 <- subset(features.matrix, mission==2|mission==4|mission==6)
  right.foot.TC6 <- subset(features.matrix, mission==8|mission==10|mission==12)
  
  group.features.row.right <- get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names)
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC4,  task.group.name = "TC4", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC5,  task.group.name = "TC5", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC6,  task.group.name = "TC6", features.names = group.features.names))
  
  features.row.right <- convert.feature.in.row(subset(right.foot.TC1, select= -c(mission, preLevel)))
  names(features.row.right) <- paste("ACR", names(features.row.right), sep = "")
  names(group.features.row.right) <- paste("ACR", names(group.features.row.right), sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  
  return(cbind(all.features.row.left, all.features.row.right))
}


#### AC-4: Public/Main function to extract features from the Apple-Catch (AC) game data set --####
## Input: 
#- table.game.setting: the game setting table
#- table.task.summary: the task summary table
#- table.frame.records: the frame record table
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: ACL or ACR
Get.AC.Game.Fetures.V2 <- function(table.game.setting, table.task.summary, table.frame.records){  
  ## rename the columns
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  ## normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  ## check where the dataframe is empty
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, invalid input data for the function [Get.AC.Game.Fetures.V1] ...")
    return()
  }
  if (nrow(table.game.setting)==0 || nrow(table.task.summary)==0 || nrow(table.frame.records)==0){
    print("Error, empty input data for the function [Get.AC.Game.Fetures.V1] ...")
    return()
  }
  
  ## function gets more pressure-related feature per task
  features.matrix <- get.AC.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  ## features extracted by the new function: get.AC.game.task.fetures.v1(), activated on 23.03.2021
  group.features.names <- c("appleCollected", "reactionTime",  "anticipationTime", "inIdealAreaTime", "timeUnderIdealArea", "timeOverIdealArea", "carMoveError", "errorTime", "finalDistance", 
                            "preSum", "preMax", "preMin", "preSd", "preMean", 
                            "preDiffSum", "preDiffMax", "preDiffMin", "preDiffSd", "preDiffMean",
                            "preGradAbsSum", "preGradSum", "preGradMax", "preGradMin", "preGradSd", "preGradMean", 
                            "preIntegrals")
  
  ## task combination 1 of the left foot with apples on the left side
  left.foot.TC1 <- subset(features.matrix, mission == 1|mission==3 | mission==5|mission==7|mission==9|mission==11|mission==13)
  
  ## task combination 2, 3, 4 of the left foot with apples on the left side and a low/middle/high level ideal pressure
  left.foot.TC2 <- subset(features.matrix, mission == 1|mission==7 )
  left.foot.TC3 <- subset(features.matrix, mission==3|mission==9|mission==13)
  left.foot.TC4 <- subset(features.matrix, mission==5|mission==11 )
  
  ## task combination 5, 6 of the left foot with apples on the left side and a low/middle/high position
  left.foot.TC5 <- subset(features.matrix, mission==1|mission==3|mission==5)
  left.foot.TC6 <- subset(features.matrix, mission==7|mission==9|mission==11)
  
  group.features.row.left <- get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names)
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC4,  task.group.name = "TC4", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC5,  task.group.name = "TC5", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.AC.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC6,  task.group.name = "TC6", features.names = group.features.names))
  
  features.row.left <- convert.feature.in.row(subset(left.foot.TC1, select= -c(mission, preLevel)))
  names(features.row.left) <- paste("ACL", names(features.row.left), sep = "")
  names(group.features.row.left) <- paste("ACL", names(group.features.row.left), sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  #names(all.features.row.left)
  
  
  # task combination 1 of the right foot with apples on the right side
  right.foot.TC1 <- subset(features.matrix, mission == 2|mission==4 | mission==6|mission==8|mission==10|mission==12|mission==14)
  
  # task combination 2, 3, 4 of the right foot with apples on the right side and a low/middle/high level ideal pressure
  right.foot.TC2 <- subset(features.matrix, mission == 2|mission==8 )
  right.foot.TC3 <- subset(features.matrix, mission==4|mission==10|mission==14)
  right.foot.TC4 <- subset(features.matrix, mission==6|mission==12 )
  
  # task combination 5, 6 of the right foot with apples on the right side and a low/middle/high position
  right.foot.TC5 <- subset(features.matrix, mission==2|mission==4|mission==6)
  right.foot.TC6 <- subset(features.matrix, mission==8|mission==10|mission==12)
  
  group.features.row.right <- get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names)
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC4,  task.group.name = "TC4", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC5,  task.group.name = "TC5", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.AC.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC6,  task.group.name = "TC6", features.names = group.features.names))
  
  features.row.right <- convert.feature.in.row(subset(right.foot.TC1, select= -c(mission, preLevel)))
  names(features.row.right) <- paste("ACR", names(features.row.right), sep = "")
  names(group.features.row.right) <- paste("ACR", names(group.features.row.right), sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  return(cbind(all.features.row.left, all.features.row.right))
}


###### -/-/- Section 3: Balloon-Flying (BF) Game Feature Extraction Functions -------------------------------------- ######

#### BF-1: Private function to extract features from the Balloon-Flying (BF) game data set by involving more pressure-related features --####
## Input: 
#- table.game.setting: a data table including game setting, normally should be one row
#- table.task.summary: a data table including game task summary, normally contains 14 rows indicating 14 game tasks
#- table.frame.records: a data table including frame records, each row contains a recording of sensor data during the game session
## Output: 
#- features.table: a data table with multiple rows including different game feature values
get.BF.game.task.fetures.v1  <- function(table.game.setting, table.task.summary, table.frame.records){
  table.frame.records$leftMtkPre <- table.frame.records$leftMtkPre/4096
  table.frame.records$rightMtkPre <- table.frame.records$rightMtkPre/4096
  table.frame.records$leftCalPre <- table.frame.records$leftCalPre/4096
  table.frame.records$rightCalPre <- table.frame.records$rightCalPre/4096
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  footSide <- table.game.setting[1, "footArea"]
  if (footSide == "LM"){
    table.frame.records$pre <- table.frame.records$leftMtkPre
  } else if (footSide == "RM"){
    table.frame.records$pre <- table.frame.records$rightMtkPre
  } else {
    print(paste("Error: invalid foot side saved in game settings", footSide))
  }
  
  if (!"footarea" %in% names(table.task.summary)){
    table.task.summary$footarea <- footSide
  }
  
  selected.vars <- c("taskId", "footarea", "pressureLevel")
  features.table <- subset(table.task.summary, select = selected.vars)
  features.table$taskId <- 1: nrow(features.table)
  features.table$smileys <- get.BF.game.smileys.counts(table.task.summary)
  features.table$restarts <- table.task.summary$restart1 + table.task.summary$restart2 + table.task.summary$restart3
  features.table$collisions <- features.table$restarts + table.task.summary$trajectoryCorrection1 + table.task.summary$trajectoryCorrection2 + table.task.summary$trajectoryCorrection3
  
  features.table$mainSmileyDistance <- mapply(get.BF.game.smiley.collision.distance, table.task.summary$MainSmileyCollectedDistanceX, table.task.summary$MainSmileyCollectedDistanceY) 
  features.table$Smiley1Distance <- mapply(get.BF.game.smiley.collision.distance, table.task.summary$SubSmiley1CollectedDistanceX, table.task.summary$SubSmiley1CollectedDistanceY) 
  features.table$Smiley2Distance <- mapply(get.BF.game.smiley.collision.distance, table.task.summary$SubSmiley2CollectedDistanceX, table.task.summary$SubSmiley2CollectedDistanceY) 
  features.table$Smiley3Distance <- mapply(get.BF.game.smiley.collision.distance, table.task.summary$SubSmiley3CollectedDistanceX, table.task.summary$SubSmiley3CollectedDistanceY) 
  
  for (taskNo in 1: nrow(features.table)) {
    task.frame.records <- subset(table.frame.records, taskId == taskNo)
    
    # features related to deviations to the ideal flying route
    position.deviation <-  abs(task.frame.records$balloonIdealPositionY - task.frame.records$balloonPositionY)
    posDevSum <- sum(position.deviation)
    posDevMax <- max(position.deviation)
    posDevMin <- min(position.deviation)
    posDevSd <- sd(position.deviation)
    posDevMean <- mean(position.deviation)
    
    features.table[taskNo, "posDevSum"] <- posDevSum
    features.table[taskNo, "posDevMax"] <- posDevMax
    features.table[taskNo, "posDevMin"] <- posDevMin
    features.table[taskNo, "posDevSd"] <- posDevSd
    features.table[taskNo, "posDevMean"] <- posDevMean
    
    # features related to pressures
    pre.values <- task.frame.records$pre
    pre.differences <- diff(pre.values)
    pre.gradients <-  c(0, abs(diff(task.frame.records$pre)))/c(1, abs(diff(task.frame.records$balloonPositionX)))
    library(pracma) # library for integrate 
    pre.integrals <- trapz(task.frame.records$timeStamp, task.frame.records$pre) # single value
    
    # summation of pressure values 
    task.pre.sum <- sum(pre.values)
    task.pre.max <- max(pre.values)
    task.pre.min <- min(pre.values)
    task.pre.sd <- sd(pre.values)
    task.pre.mean <- mean(pre.values)
    
    task.pre.diff.sum <- sum(pre.differences)
    task.pre.diff.max <- max(pre.differences)
    task.pre.diff.min <- min(pre.differences)
    task.pre.diff.sd <- sd(pre.differences)
    task.pre.diff.mean <- mean(pre.differences)
    
    task.pre.grad.sum.abs <- sum(abs(pre.gradients))
    task.pre.grad.sum <- sum(pre.gradients)
    task.pre.grad.max <- max(pre.gradients)
    task.pre.grad.min <- min(pre.gradients)
    task.pre.grad.sd <- sd(pre.gradients)
    task.pre.grad.mean <- mean(pre.gradients)
    
    features.table[taskNo, "preSum"] <- task.pre.sum
    features.table[taskNo, "preMax"] <- task.pre.max
    features.table[taskNo, "preMin"] <- task.pre.min
    features.table[taskNo, "preSd"] <- task.pre.sd
    features.table[taskNo, "preMean"] <- task.pre.mean
    
    features.table[taskNo, "preDiffSum"] <- task.pre.diff.sum
    features.table[taskNo, "preDiffMax"] <- task.pre.diff.max
    features.table[taskNo, "preDiffMin"] <- task.pre.diff.min
    features.table[taskNo, "preDiffSd"] <- task.pre.diff.sd
    features.table[taskNo, "preDiffMean"] <- task.pre.diff.mean
    
    features.table[taskNo, "preGradAbsSum"] <- task.pre.grad.sum.abs
    features.table[taskNo, "preGradSum"] <- task.pre.grad.sum
    features.table[taskNo, "preGradMax"] <- task.pre.grad.max
    features.table[taskNo, "preGradMin"] <- task.pre.grad.min
    features.table[taskNo, "preGradSd"] <- task.pre.grad.sd
    features.table[taskNo, "preGradMean"] <- task.pre.grad.mean
    
    features.table[taskNo, "preIntegrals"] <- pre.integrals
  }
  
  # limit the significant digitals unitively
  is.num <- sapply(features.table, is.numeric)
  features.table[is.num] <- lapply(features.table[is.num], round, 3)
  
  # edit the column names of the feature table
  names(features.table) <- c("mission","footArea", "preLevel", "smileys", "restarts", "collisions", "mainSmileyDistance", "subSmiley1Distance", "subSmiley2Distance","subSmiley3Distance",
                             "posDevSum", "posDevMax", "posDevMin", "posDevSd", "posDevMean",
                             "preSum", "preMax", "preMin", "preSd", "preMean",
                             "preDiffSum", "preDiffMax", "preDiffMin", "preDiffSd", "preDiffMean",
                             "preGradAbsSum", "preGradSum", "preGradMax", "preGradMin", "preGradSd", "preGradMean",
                             "preIntegrals")
  #print(features.table)
  
  return(features.table)
}


#### BF-2: Private function to define the Balloon-Flying (BF) game task combinations --####
## Input: 
#- features.matrix: a data table with multiple rows including different game feature values
#- foot: "R" or "L" indicating the right or left foot
## Output: 
#- task.group.features.row: a data table with only one row including extracted feature values from different task combinations
set.BF.game.task.combinations.v1 <- function(features.matrix, foot){
  # deactivated on 23.03.2021
  # features extracted by the old functions: extract.features.balloon.game.right() or extract.features.balloon.game.left()
  #group.features.names <- c("smileys",  "collisions", "mainSmileyDistance", "subSmiley1Distance", "subSmiley2Distance", "subSmiley3Distance", "posDevSum", "preGraSum")
  
  # activated on 23.03.2021
  # features extracted by the new function: extract.features.balloon.game2()
  group.features.names <- c("smileys",  "collisions", "mainSmileyDistance", "subSmiley1Distance", "subSmiley2Distance", "subSmiley3Distance", 
                            "posDevSum", "posDevMax", "posDevMin", "posDevSd", "posDevMean",
                            "preSum", "preMax", "preMin", "preSd", "preMean",
                            "preDiffSum", "preDiffMax", "preDiffMin", "preDiffSd", "preDiffMean",
                            "preGradAbsSum", "preGradSum", "preGradMax", "preGradMin", "preGradSd", "preGradMean",
                            "preIntegrals")
  
  group.features.row <- c()
  
  all.tasks <- features.matrix
  low.pre.tasks <- subset(features.matrix, mission != 1 & mission != 3 & mission != 5  & mission != 7 & mission != 9  & mission != 11)
  mid.pre.tasks <- subset(features.matrix, mission == 1 | mission == 3 | mission == 7 | mission == 9 )
  hig.pre.tasks <- subset(features.matrix, mission == 5 | mission == 11)
  
  group.features.row <- get.BF.game.task.combination.fetures.v1( group.features.matrix = all.tasks, task.group.name = "TC1", features.names = group.features.names)
  group.features.row <- cbind(group.features.row, get.BF.game.task.combination.fetures.v1( group.features.matrix = low.pre.tasks, task.group.name = "TC2", features.names = group.features.names))
  group.features.row <- cbind(group.features.row, get.BF.game.task.combination.fetures.v1( group.features.matrix = mid.pre.tasks, task.group.name = "TC3", features.names = group.features.names))
  group.features.row <- cbind(group.features.row, get.BF.game.task.combination.fetures.v1( group.features.matrix = hig.pre.tasks, task.group.name = "TC4", features.names = group.features.names))
  
  return(group.features.row)
}


#### BF-3: Private function to extract features from the Balloon-Flying (BF) game task combinations --####
## Input: 
#- group.features.matrix: a data table with multiple rows including different game feature values
#- task.group.name: name of the task combination, e.g., "TC1"
#- features.names: names of features extracted from each game task, e.g., "smileys",  "collisions", etc.
## Output: 
#- task.group.features.row: a data table with only one row including extracted feature values from different task combinations
get.BF.game.task.combination.fetures.v1 <- function(group.features.matrix, task.group.name, features.names){
  # print(paste(task.group.name, features.names))
  # names(features.table) <- c("mission", "idealPreLeft", "idealPreRight", "footAreaLeft", "footAreaRight", "executionTime",
  # "anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  #features.names <- c("anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  group.feature.names <- c()
  task.group.features.row <- c()
  for (feature.name in features.names) {
    group.feature.sum.name <- paste(feature.name, "Sum", task.group.name, sep = "")
    group.feature.sum.value <- sum(group.features.matrix[, feature.name])
    
    group.feature.mean.name <- paste(feature.name, "Mean", task.group.name,  sep = "")
    group.feature.mean.value <- mean(group.features.matrix[, feature.name])
    
    group.feature.sd.name <- paste(feature.name, "Sd", task.group.name, sep = "")
    group.feature.sd.value <- sd(group.features.matrix[, feature.name])
    
    group.feature.names <- c(group.feature.names, group.feature.sum.name, group.feature.mean.name, group.feature.sd.name)
    group.feature.df <- data.frame(group.feature.sum.value, group.feature.mean.value, group.feature.sd.value)
    
    if (length(task.group.features.row) == 0){
      task.group.features.row <- group.feature.df
    } else {
      task.group.features.row <- cbind(task.group.features.row, group.feature.df)
    }
  }
  names(task.group.features.row) <- group.feature.names
  
  return(task.group.features.row)
}


#### BF-4: Private function to calculate the collected smileys in a mission of the Balloon-Flying (BF) game data set --####
## Input: 
#- task.summaries: the data frame of task summary table
## Output: 
#- counts: a vector keeps the count of smileys
get.BF.game.smileys.counts <- function(task.summaries){
  counts <- c()
  for(index in 1: nrow(task.summaries)){
    count <- 0
    if( task.summaries[index, "MainSmileyCollectedDistanceX"] != 0 && task.summaries[index, "MainSmileyCollectedDistanceY"] != 0 ){
      count <- count + 10
    }
    if( task.summaries[index, "SubSmiley1CollectedDistanceX"] != 0 && task.summaries[index, "SubSmiley1CollectedDistanceY"] != 0 ){
      count <- count + 1
    }
    if( task.summaries[index, "SubSmiley2CollectedDistanceX"] != 0 && task.summaries[index, "SubSmiley2CollectedDistanceY"] != 0 ){
      count <- count + 1
    }
    if( task.summaries[index, "SubSmiley3CollectedDistanceX"] != 0 && task.summaries[index, "SubSmiley3CollectedDistanceY"] != 0 ){
      count <- count + 1
    }
    counts <- c(counts, count)
  }
  # print(counts)
  return(counts)
}


#### BF-5: Private function to calculate the collected smileys in a mission of the Balloon-Flying (BF) game data set --####
## Input: 
#- x: the x axis distance by collision
#- y: the y axis distance by collision
## Output: the direct distance in a value 
#- a value indicating the  vector keeps the count of smileys
get.BF.game.smiley.collision.distance <- function(x,y){
  if (x==0 && y==0){
    ## the smiley was not collected at all
    return(1)
  } else {
    return(sqrt(x*x + y*y))
  }
}


#### BF-6: Public/Main function to extract features from the Balloon-Flying (BF) game data set --####
## Input: 
#- foot: "R" or "L" indicating the right or left foot
#- game.setting.path: the path string where the game setting table was saved
#- task.summary.path: the path string where the task summary table was saved
#- frame.record.path: the path string where the frame record table was saved
## Output: 
#- final.features.row: a data table with only one row including extracted feature values from different task combinations
Get.BF.Game.Fetures.V1 <- function(foot.side, game.setting.path, task.summary.path, frame.record.path){
  if (!file.exists(game.setting.path)){
    print(paste(game.setting.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(task.summary.path)){
    print(paste(task.summary.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(frame.record.path)){
    print(paste(frame.record.path, "  is missing ..."))
    return()
  }
  
  table.game.setting <- read.csv(file=game.setting.path, header=TRUE, sep=',')
  table.task.summary <- read.csv(file=task.summary.path, header=TRUE, sep=',')
  table.frame.records <- read.csv(file=frame.record.path, header=TRUE, sep=',')
  
  # reedit the column names
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  if (foot.side == "R"){
    # activate new feature extraction involving more pressure-related features on 23.03.2021
    features.right <- get.BF.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
    
    groups.features.row <- set.BF.game.task.combinations.v1(features.right, foot.side)
    features.right.filtered <- subset(features.right, select= -c(mission, footArea, preLevel, restarts ))  
    features.row <- convert.feature.in.row(features.right.filtered)
    names(features.row) <- paste("BFR", names(features.row),  sep = "")
    names(groups.features.row) <- paste("BFR", names(groups.features.row),  sep = "")
    final.features.row <- cbind(features.row, groups.features.row)
    return(final.features.row)
  } else if (foot.side == "L"){
    features.left <- get.BF.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
    groups.features.row <- set.BF.game.task.combinations.v1(features.left, foot.side)
    features.left.filtered <- subset(features.left, select= -c(mission, footArea, preLevel,restarts ))         
    features.row <- convert.feature.in.row(features.left.filtered)
    names(features.row) <- paste("BFL", names(features.row), sep = "")
    names(groups.features.row) <- paste("BFL", names(groups.features.row), sep = "")
    final.features.row <- cbind(features.row, groups.features.row)
    return(final.features.row)
  }
  return(NULL)
}


#### BF-7: Public/Main function to extract features from the Balloon-Flying (BF) game data set --####
## Input: 
#- foot: "R" or "L" indicating the right or left foot
#- table.game.setting: the game setting table
#- table.task.summary: the task summary table 
#- table.frame.records: the frame record table 
## Output: 
#- final.features.row: a data table with only one row including extracted feature values from different task combinations
Get.BF.Game.Fetures.V2 <- function(foot.side, table.game.setting, table.task.summary, table.frame.records){
  # reedit the column names
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  if (foot.side == "R"){
    # activate new feature extraction involving more pressure-related features on 23.03.2021
    features.right <- get.BF.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
    
    groups.features.row <- set.BF.game.task.combinations.v1(features.right, foot.side)
    features.right.filtered <- subset(features.right, select= -c(mission, footArea, preLevel, restarts ))  
    features.row <- convert.feature.in.row(features.right.filtered)
    names(features.row) <- paste("BFR", names(features.row),  sep = "")
    names(groups.features.row) <- paste("BFR", names(groups.features.row),  sep = "")
    final.features.row <- cbind(features.row, groups.features.row)
    return(final.features.row)
  } else if (foot.side == "L"){
    features.left <- get.BF.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
    groups.features.row <- set.BF.game.task.combinations.v1(features.left, foot.side)
    features.left.filtered <- subset(features.left, select= -c(mission, footArea, preLevel,restarts ))         
    features.row <- convert.feature.in.row(features.left.filtered)
    names(features.row) <- paste("BFL", names(features.row), sep = "")
    names(groups.features.row) <- paste("BFL", names(groups.features.row), sep = "")
    final.features.row <- cbind(features.row, groups.features.row)
    return(final.features.row)
  }
  return(NULL)
}


###### -/-/- Section 4: Cross-Pressure (CP) Game Feature Extraction Functions -------------------------------------- ######

#### CP-1: Private function to extract features from the Cross-Pressure (CP) game data set by involving more pressure-related features --####
## Input: 
#- table.game.setting: a data table including game setting, normally should be one row
#- table.task.summary: a data table including game task summary, normally contains 14 rows indicating 14 game tasks
#- table.frame.records: a data table including frame records, each row contains a recording of sensor data during the game session
## Output: 
#- features.table: a data table with multiple rows including different game feature values
get.CP.game.task.fetures.v1 <- function(table.game.setting, table.task.summary, table.frame.records ){
  # prepare the data, i.e. normalize the pressures, timeStamp...
  #names(table.game.setting )[1] <- "version"
  #names(table.task.summary )[1] <- "taskId"
  #names(table.frame.records )[1] <- "taskId"
  table.frame.records$leftMtkPre <- table.frame.records$leftMtkPre/4096
  table.frame.records$rightMtkPre <- table.frame.records$rightMtkPre/4096
  table.frame.records$leftCalPre <- table.frame.records$leftCalPre/4096
  table.frame.records$rightCalPre <- table.frame.records$rightCalPre/4096
  #table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # build the features.table
  selected.vars <- c("taskId", "idealPreLeftFoot",  "idealPreRightFoot", "leftFootArea", "rightFootArea", "reactionTime", "executionTime", "errorTime", "releaseTime")
  features.table <- subset(table.task.summary , select = selected.vars)
  features.table$taskId <- 1: nrow(features.table )
  
  # check failed tasks and add values to "reactionTime" and "anticipationTime" to replace 0
  failed.reaction.time <- 25
  failed.error.time <- 4.5
  failed.release.time <- 25
  for (n.task in 1:nrow(features.table)) {
    if (features.table$executionTime[n.task]==0&& features.table$reactionTime[n.task]==0){
      features.table$reactionTime[n.task] <- failed.reaction.time
      print(paste("Set the reaction time of failed task", n.task, "to max. allowed time:", failed.reaction.time))
      print(features.table)
    }
    
    if (features.table$executionTime[n.task]==0&& features.table$errorTime[n.task]==0){
      features.table$errorTime[n.task] <- failed.error.time
      print(paste("Set the error time of failed task", n.task, "to max. allowed time:", failed.error.time))
      print(features.table)
    }
    
    if (features.table$executionTime[n.task]==0&& features.table$releaseTime[n.task]==0){
      features.table$releaseTime[n.task] <- failed.release.time
      print(paste("Set the release time of failed task", n.task, "to max. allowed time:", failed.release.time))
      print(features.table)
    }
  }
  
  for (taskNo in 1: nrow(table.task.summary)) {
    task.frame.records <- subset(table.frame.records, taskId == taskNo)
    reaction.frame.records <- subset(task.frame.records, status == "REACTION")
    execution.frame.records <- subset(task.frame.records, status == "EXECUTION")
    
    task.summary <- subset(table.task.summary, taskId == taskNo)
    left.foot.area <- task.summary[1, "leftFootArea"]
    right.foot.area <- task.summary[1, "rightFootArea"]
    
    # get pressure values of the left foot 
    if (left.foot.area == "lf"){
      pre.values.left <- task.frame.records$leftMtkPre
      pre.values.left.reaction <- reaction.frame.records$leftMtkPre
      pre.values.left.execution <- execution.frame.records$leftMtkPre
    } else if (left.foot.area == "lb"){
      pre.values.left <- task.frame.records$leftCalPre
      pre.values.left.reaction <- reaction.frame.records$leftCalPre
      pre.values.left.execution <- execution.frame.records$leftCalPre
    } else {
      # empty
      pre.values.left <- rep(0, nrow(task.frame.records))
      pre.values.left.reaction <- rep(0, nrow(reaction.frame.records))
      pre.values.left.execution <- rep(0, nrow(execution.frame.records))
    }
    
    # get pressure values of the right foot 
    if (right.foot.area == "rf"){
      pre.values.right <- task.frame.records$rightMtkPre
      pre.values.right.reaction <- reaction.frame.records$rightMtkPre
      pre.values.right.execution <- execution.frame.records$rightMtkPre
    } else if (right.foot.area == "rb"){
      pre.values.right <- task.frame.records$rightCalPre
      pre.values.right.reaction <- reaction.frame.records$rightCalPre
      pre.values.right.execution <- execution.frame.records$rightCalPre
    } else {
      # empty
      pre.values.right <- rep(0, nrow(task.frame.records))
      pre.values.right.reaction <- rep(0, nrow(reaction.frame.records))
      pre.values.right.execution <- rep(0, nrow(execution.frame.records))
    }
    
    library(pracma) # library for integrate 
    reaction.pre.integrals.left <- trapz(reaction.frame.records$timeStamp, pre.values.left.reaction)
    reaction.pre.integrals.right <- trapz(reaction.frame.records$timeStamp, pre.values.right.reaction)
    features.table[taskNo, "preReaIntegralsLeft"] <- reaction.pre.integrals.left
    features.table[taskNo, "preReaIntegralsRight"] <- reaction.pre.integrals.right
    
    # execution phase
    # summation of pressure values of the left foot of the execution phase
    if (length(pre.values.left.execution)==0){
      print(paste("WARNING: no execution phase detected by task", taskNo, left.foot.area))
      pre.values <- rep(0, 5)
      pre.differences <- rep(0, 5)
      pre.gradients <- rep(0, 5)
      pre.integrals <- 0
    } else {
      pre.values <- pre.values.left.execution
      pre.differences <- diff(pre.values)
      pre.gradients <- c(0, abs(diff(pre.values)))/c(1, abs(diff(execution.frame.records$timeStamp)))
      pre.integrals <- trapz(execution.frame.records$timeStamp, pre.values.left.execution)
    }
    
    task.pre.sum <- sum(pre.values)
    task.pre.max <- max(pre.values)
    task.pre.min <- min(pre.values)
    task.pre.sd <- sd(pre.values)
    task.pre.mean <- mean(pre.values)
    
    task.pre.diff.sum <- sum(pre.differences)
    task.pre.diff.max <- max(pre.differences)
    task.pre.diff.min <- min(pre.differences)
    task.pre.diff.sd <- sd(pre.differences)
    task.pre.diff.mean <- mean(pre.differences)
    
    task.pre.grad.sum.abs <- sum(abs(pre.gradients))
    task.pre.grad.sum <- sum(pre.gradients)
    task.pre.grad.max <- max(pre.gradients)
    task.pre.grad.min <- min(pre.gradients)
    task.pre.grad.sd <- sd(pre.gradients)
    task.pre.grad.mean <- mean(pre.gradients)
    
    features.table[taskNo, "preSumLeft"] <- task.pre.sum
    features.table[taskNo, "preMaxLeft"] <- task.pre.max
    features.table[taskNo, "preMinLeft"] <- task.pre.min
    features.table[taskNo, "preSdLeft"] <- task.pre.sd
    features.table[taskNo, "preMeanLeft"] <- task.pre.mean
    
    features.table[taskNo, "preDiffSumLeft"] <- task.pre.diff.sum
    features.table[taskNo, "preDiffMaxLeft"] <- task.pre.diff.max
    features.table[taskNo, "preDiffMinLeft"] <- task.pre.diff.min
    features.table[taskNo, "preDiffSdLeft"] <- task.pre.diff.sd
    features.table[taskNo, "preDiffMeanLeft"] <- task.pre.diff.mean
    
    features.table[taskNo, "preGradAbsSumLeft"] <- task.pre.grad.sum.abs
    features.table[taskNo, "preGradSumLeft"] <- task.pre.grad.sum
    features.table[taskNo, "preGradMaxLeft"] <- task.pre.grad.max
    features.table[taskNo, "preGradMinLeft"] <- task.pre.grad.min
    features.table[taskNo, "preGradSdLeft"] <- task.pre.grad.sd
    features.table[taskNo, "preGradMeanLeft"] <- task.pre.grad.mean
    
    features.table[taskNo, "preExeIntegralsLeft"] <- pre.integrals
    
    # execution phase
    # summation of pressure values of the right foot of the execution phase
    if (length(pre.values.right.execution)==0){
      print(paste("WARNING: no execution phase detected by task", taskNo, right.foot.area))
      pre.values <- rep(0, 5)
      pre.differences <- rep(0, 5)
      pre.gradients <- rep(0, 5)
      pre.integrals <- 0
    } else {
      pre.values <- pre.values.right.execution
      pre.differences <- diff(pre.values)
      pre.gradients <- c(0, abs(diff(pre.values)))/c(1, abs(diff(execution.frame.records$timeStamp)))
      pre.integrals <- trapz(execution.frame.records$timeStamp, pre.values.right.execution)
    }
    
    task.pre.sum <- sum(pre.values)
    task.pre.max <- max(pre.values)
    task.pre.min <- min(pre.values)
    task.pre.sd <- sd(pre.values)
    task.pre.mean <- mean(pre.values)
    
    task.pre.diff.sum <- sum(pre.differences)
    task.pre.diff.max <- max(pre.differences)
    task.pre.diff.min <- min(pre.differences)
    task.pre.diff.sd <- sd(pre.differences)
    task.pre.diff.mean <- mean(pre.differences)
    
    task.pre.grad.sum.abs <- sum(abs(pre.gradients))
    task.pre.grad.sum <- sum(pre.gradients)
    task.pre.grad.max <- max(pre.gradients)
    task.pre.grad.min <- min(pre.gradients)
    task.pre.grad.sd <- sd(pre.gradients)
    task.pre.grad.mean <- mean(pre.gradients)
    
    features.table[taskNo, "preSumRight"] <- task.pre.sum
    features.table[taskNo, "preMaxRight"] <- task.pre.max
    features.table[taskNo, "preMinRight"] <- task.pre.min
    features.table[taskNo, "preSdRight"] <- task.pre.sd
    features.table[taskNo, "preMeanRight"] <- task.pre.mean
    
    features.table[taskNo, "preDiffSumRight"] <- task.pre.diff.sum
    features.table[taskNo, "preDiffMaxRight"] <- task.pre.diff.max
    features.table[taskNo, "preDiffMinRight"] <- task.pre.diff.min
    features.table[taskNo, "preDiffSdRight"] <- task.pre.diff.sd
    features.table[taskNo, "preDiffMeanRight"] <- task.pre.diff.mean
    
    features.table[taskNo, "preGradAbsSumRight"] <- task.pre.grad.sum.abs
    features.table[taskNo, "preGradSumRight"] <- task.pre.grad.sum
    features.table[taskNo, "preGradMaxRight"] <- task.pre.grad.max
    features.table[taskNo, "preGradMinRight"] <- task.pre.grad.min
    features.table[taskNo, "preGradSdRight"] <- task.pre.grad.sd
    features.table[taskNo, "preGradMeanRight"] <- task.pre.grad.mean
    
    features.table[taskNo, "preExeIntegralsRight"] <- pre.integrals
    
  }
  
  # limit the significant digitals unitively
  is.num <- sapply(features.table, is.numeric)
  features.table[is.num] <- lapply(features.table[is.num], round, 3)
  
  # edit the column names of the feature table
  names(features.table)[1:9] <- c("mission", "idealPreLeft", "idealPreRight", "footAreaLeft", "footAreaRight", "anticipationTime", "executionTime", "errorTime", "reactionTime")
  
  #print(features.table)
  
  return(features.table)
}


#### CP-2: Private function to extract features from the Cross-Pressure (CP) game task combinations --####
## Input: 
#- group.features.matrix: a data table with multiple rows including different game feature values
#- task.group.name: name of the task combination, e.g., "TC1"
#- features.names: names of features extracted from each game task, e.g., "smileys",  "collisions", etc.
## Output: 
#- task.group.features.row: a data table with only one row including extracted feature values from different task combinations
get.CP.game.task.combination.fetures.v1 <- function(group.features.matrix, task.group.name, features.names){
  
  # names(features.table) <- c("mission", "idealPreLeft", "idealPreRight", "footAreaLeft", "footAreaRight", "executionTime",
  # "anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  #features.names <- c("anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  group.feature.names <- c()
  task.group.features.row <- c()
  for (feature.name in features.names) {
    group.feature.sum.name <- paste(feature.name, "Sum", task.group.name, sep = "")
    group.feature.sum.value <- sum(group.features.matrix[, feature.name])
    
    group.feature.mean.name <- paste(feature.name, "Mean", task.group.name, sep = "")
    group.feature.mean.value <- mean(group.features.matrix[, feature.name])
    
    group.feature.sd.name <- paste(feature.name, "Sd", task.group.name, sep = "")
    group.feature.sd.value <- sd(group.features.matrix[, feature.name])
    
    group.feature.names <- c(group.feature.names, group.feature.sum.name, group.feature.mean.name, group.feature.sd.name)
    group.feature.df <- data.frame(group.feature.sum.value, group.feature.mean.value, group.feature.sd.value)
    
    if (length(task.group.features.row) == 0){
      task.group.features.row <- group.feature.df
    } else {
      task.group.features.row <- cbind(task.group.features.row, group.feature.df)
    }
  }
  names(task.group.features.row) <- group.feature.names
  
  return(task.group.features.row)
}


#### CP-3: Public/Main function to extract features from the Cross-Pressure (CP) game data set --####
## Input: 
#- game.setting.path: the path string where the game setting table was saved
#- task.summary.path: the path string where the task summary table was saved
#- frame.record.path: the path string where the frame record table was saved
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: CPL or CPR
Get.CP.Game.Fetures.V1 <- function(game.setting.path, task.summary.path, frame.record.path){
  if (!file.exists(game.setting.path)){
    print(paste(game.setting.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(task.summary.path)){
    print(paste(task.summary.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(frame.record.path)){
    print(paste(frame.record.path, "  is missing ..."))
    return()
  }
  
  table.game.setting <- read.csv(file=game.setting.path, header=TRUE, sep=',')
  table.task.summary <- read.csv(file=task.summary.path, header=TRUE, sep=',')
  table.frame.records <- read.csv(file=frame.record.path, header=TRUE, sep=',')
  
  # reedit the column names
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  # activate new feature extraction involving more pressure-related features on 23.03.2021
  features.table <- get.CP.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  # features extracted by the new function: get.CP.game.task.fetures.v1()
  group.features.names.left <- c("anticipationTime",  "errorTime", "reactionTime", 
                                 "preReaIntegralsLeft",
                                 "preSumLeft", "preMaxLeft", "preMinLeft", "preSdLeft", "preMeanLeft",
                                 "preDiffSumLeft", "preDiffMaxLeft", "preDiffMinLeft", "preDiffSdLeft", "preDiffMeanLeft",
                                 "preGradAbsSumLeft", "preGradSumLeft", "preGradMaxLeft", "preGradMinLeft", "preGradSdLeft", "preGradMeanLeft",
                                 "preExeIntegralsLeft")
  
  group.features.names.right <- c("anticipationTime",  "errorTime", "reactionTime", 
                                  "preReaIntegralsRight",
                                  "preSumRight", "preMaxRight", "preMinRight", "preSdRight", "preMeanRight",
                                  "preDiffSumRight", "preDiffMaxRight", "preDiffMinRight", "preDiffSdRight", "preDiffMeanRight",
                                  "preGradAbsSumRight", "preGradSumRight", "preGradMaxRight", "preGradMinRight", "preGradSdRight", "preGradMeanRight",
                                  "preExeIntegralsRight")
  
  group.features.row.left <- c()
  group.features.row.right <- c()
  
  # task combination 1 of the left foot
  left.foot.TC1 <- subset(features.table, mission == 1|mission==2 | mission==9|mission==10)
  # task combination 2 of the left foot with the low ideal pressure level
  left.foot.TC2 <- subset(features.table, mission == 1|mission==2)
  # task combination 3 of the left foot with the higher ideal pressure level
  left.foot.TC3 <- subset(features.table, mission==9|mission==10)
  
  
  # task combination 1 of the right foot
  right.foot.TC1 <- subset(features.table, mission == 3|mission==4 | mission==11|mission==12)
  # task combination 2 of the right foot with the low ideal pressure level
  right.foot.TC2 <- subset(features.table, mission == 3|mission==4)
  # task combination 3 of the right foot with the higher ideal pressure level
  right.foot.TC3 <- subset(features.table, mission==11|mission==12)
  
  
  # task combination 1 of both feet
  both.feet.TC1 <- subset(features.table, mission == 5|mission==6 | mission==7|mission==8|mission == 13|mission==14 | mission==15|mission==16)
  # task combination 2 of both feet with the low ideal pressure level
  both.feet.TC2 <- subset(features.table, mission == 5|mission==6 | mission==7|mission==8)
  # task combination 3 of both feet with the high ideal pressure level
  both.feet.TC3 <- subset(features.table, mission == 13|mission==14 | mission==15|mission==16)
  
  ## summary left foot features
  succeedTasksLeft <- nrow(left.foot.TC1[left.foot.TC1$anticipationTime<5&left.foot.TC1$errorTime<1, ])
  succeedTasksLeft <- succeedTasksLeft+nrow(both.feet.TC1[both.feet.TC1$anticipationTime<5&both.feet.TC1$errorTime<1, ])
  group.features.row.left <- data.frame(succeedTasksLeft)
  
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC1,  task.group.name = "TCB1", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC2,  task.group.name = "TCB2", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC3,  task.group.name = "TCB3", features.names = group.features.names.left))
  
  left.feature.table <- rbind(left.foot.TC1, both.feet.TC1)
  features.row.left <- convert.feature.in.row(subset(left.feature.table, select= group.features.names.left))
  names(features.row.left) <- paste("CPL", names(features.row.left),  sep = "")
  names(group.features.row.left) <- paste("CPL", names(group.features.row.left),  sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  
  ## summary right foot features
  succeedTasksRight <- nrow(right.foot.TC1[right.foot.TC1$anticipationTime<5&right.foot.TC1$errorTime<1, ])
  succeedTasksRight <- succeedTasksRight+nrow(both.feet.TC1[both.feet.TC1$anticipationTime<5&both.feet.TC1$errorTime<1, ])
  group.features.row.right <- data.frame(succeedTasksRight)
  
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC1,  task.group.name = "TCB1", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC2,  task.group.name = "TCB2", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC3,  task.group.name = "TCB3", features.names = group.features.names.right))
  
  right.feature.table <- rbind(right.foot.TC1, both.feet.TC1)
  features.row.right <- convert.feature.in.row(subset(right.feature.table, select= group.features.names.right))
  names(features.row.right) <- paste("CPR", names(features.row.right),  sep = "")
  names(group.features.row.right) <- paste("CPR", names(group.features.row.right),  sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  
  return(cbind(all.features.row.left, all.features.row.right))
}



#### CP-4: Public/Main function to extract features from the Cross-Pressure (CP) game data set --####
## Input: 
#- table.game.setting: the game setting table
#- table.task.summary: the task summary table 
#- table.frame.records: the frame record table 
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: CPL or CPR
Get.CP.Game.Fetures.V2 <- function(table.game.setting, table.task.summary, table.frame.records){
  # reedit the column names
  names(table.game.setting )[1] <- "version"
  names(table.task.summary )[1] <- "taskId"
  names(table.frame.records )[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  # activate new feature extraction involving more pressure-related features on 23.03.2021
  features.table <- get.CP.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  # features extracted by the new function: get.CP.game.task.fetures.v1()
  group.features.names.left <- c("anticipationTime",  "errorTime", "reactionTime", 
                                 "preReaIntegralsLeft",
                                 "preSumLeft", "preMaxLeft", "preMinLeft", "preSdLeft", "preMeanLeft",
                                 "preDiffSumLeft", "preDiffMaxLeft", "preDiffMinLeft", "preDiffSdLeft", "preDiffMeanLeft",
                                 "preGradAbsSumLeft", "preGradSumLeft", "preGradMaxLeft", "preGradMinLeft", "preGradSdLeft", "preGradMeanLeft",
                                 "preExeIntegralsLeft")
  
  group.features.names.right <- c("anticipationTime",  "errorTime", "reactionTime", 
                                  "preReaIntegralsRight",
                                  "preSumRight", "preMaxRight", "preMinRight", "preSdRight", "preMeanRight",
                                  "preDiffSumRight", "preDiffMaxRight", "preDiffMinRight", "preDiffSdRight", "preDiffMeanRight",
                                  "preGradAbsSumRight", "preGradSumRight", "preGradMaxRight", "preGradMinRight", "preGradSdRight", "preGradMeanRight",
                                  "preExeIntegralsRight")
  
  group.features.row.left <- c()
  group.features.row.right <- c()
  
  # task combination 1 of the left foot
  left.foot.TC1 <- subset(features.table, mission == 1|mission==2 | mission==9|mission==10)
  # task combination 2 of the left foot with the low ideal pressure level
  left.foot.TC2 <- subset(features.table, mission == 1|mission==2)
  # task combination 3 of the left foot with the higher ideal pressure level
  left.foot.TC3 <- subset(features.table, mission==9|mission==10)
  
  
  # task combination 1 of the right foot
  right.foot.TC1 <- subset(features.table, mission == 3|mission==4 | mission==11|mission==12)
  # task combination 2 of the right foot with the low ideal pressure level
  right.foot.TC2 <- subset(features.table, mission == 3|mission==4)
  # task combination 3 of the right foot with the higher ideal pressure level
  right.foot.TC3 <- subset(features.table, mission==11|mission==12)
  
  
  # task combination 1 of both feet
  both.feet.TC1 <- subset(features.table, mission == 5|mission==6 | mission==7|mission==8|mission == 13|mission==14 | mission==15|mission==16)
  # task combination 2 of both feet with the low ideal pressure level
  both.feet.TC2 <- subset(features.table, mission == 5|mission==6 | mission==7|mission==8)
  # task combination 3 of both feet with the high ideal pressure level
  both.feet.TC3 <- subset(features.table, mission == 13|mission==14 | mission==15|mission==16)
  
  ## summary left foot features
  succeedTasksLeft <- nrow(left.foot.TC1[left.foot.TC1$anticipationTime<5&left.foot.TC1$errorTime<1, ])
  succeedTasksLeft <- succeedTasksLeft+nrow(both.feet.TC1[both.feet.TC1$anticipationTime<5&both.feet.TC1$errorTime<1, ])
  group.features.row.left <- data.frame(succeedTasksLeft)
  
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC1,  task.group.name = "TCB1", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC2,  task.group.name = "TCB2", features.names = group.features.names.left))
  group.features.row.left <- cbind(group.features.row.left, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC3,  task.group.name = "TCB3", features.names = group.features.names.left))
  
  left.feature.table <- rbind(left.foot.TC1, both.feet.TC1)
  features.row.left <- convert.feature.in.row(subset(left.feature.table, select= group.features.names.left))
  names(features.row.left) <- paste("CPL", names(features.row.left),  sep = "")
  names(group.features.row.left) <- paste("CPL", names(group.features.row.left),  sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  
  ## summary right foot features
  succeedTasksRight <- nrow(right.foot.TC1[right.foot.TC1$anticipationTime<5&right.foot.TC1$errorTime<1, ])
  succeedTasksRight <- succeedTasksRight+nrow(both.feet.TC1[both.feet.TC1$anticipationTime<5&both.feet.TC1$errorTime<1, ])
  group.features.row.right <- data.frame(succeedTasksRight)
  
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC1,  task.group.name = "TCB1", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC2,  task.group.name = "TCB2", features.names = group.features.names.right))
  group.features.row.right <- cbind(group.features.row.right, get.CP.game.task.combination.fetures.v1( group.features.matrix = both.feet.TC3,  task.group.name = "TCB3", features.names = group.features.names.right))
  
  right.feature.table <- rbind(right.foot.TC1, both.feet.TC1)
  features.row.right <- convert.feature.in.row(subset(right.feature.table, select= group.features.names.right))
  names(features.row.right) <- paste("CPR", names(features.row.right),  sep = "")
  names(group.features.row.right) <- paste("CPR", names(group.features.row.right),  sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  
  return(cbind(all.features.row.left, all.features.row.right))
}


###### -/-/- Section 5: Island-Jump (IJ) Game Feature Extraction Functions -------------------------------------- ######

#### IJ-1: Private function to extract features from the Island-Jump (IJ) game data set by involving more pressure-related features --####
## Input: 
#- table.game.setting: a data table including game setting, normally should be one row
#- table.task.summary: a data table including game task summary, normally contains 14 rows indicating 14 game tasks
#- table.frame.records: a data table including frame records, each row contains a recording of sensor data during the game session
## Output: 
#- features.table: a data table with multiple rows including different game feature values
get.IJ.game.task.fetures.v1 <- function(table.game.setting, table.task.summary, table.frame.records ){
  names(table.game.setting)[1] <- "version"
  names(table.task.summary)[1] <- "jumpNo"
  names(table.frame.records)[1] <- "taskId"
  
  
  table.frame.records$leftMtkPre <- table.frame.records$leftMtkPre/4096
  table.frame.records$rightMtkPre <- table.frame.records$rightMtkPre/4096
  table.frame.records$leftCalPre <- table.frame.records$leftCalPre/4096
  table.frame.records$rightCalPre <- table.frame.records$rightCalPre/4096
  
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  ## format task summary and frame records
  table.frame.records.fixed <- subset(table.frame.records,  gockelStatus!="END"&gockelStatus!="JUMP")
  rows.to.keep <- rep(TRUE, nrow(table.task.summary))
  table.frame.records.clean <- c()
  for(summary.row in 1:nrow(table.task.summary)){
    jump.no <- table.task.summary$jumpNo[summary.row]
    one.jump.task.summary <- subset(table.task.summary, jumpNo == jump.no) 
    one.jump.frame.records <- subset(table.frame.records.fixed, jumpNo == jump.no)
    one.jump.frame.records$timeStamp <- one.jump.frame.records$timeStamp - one.jump.frame.records$timeStamp[1]
    
    if  (nrow(one.jump.task.summary) > 1){
      if (length(unique(one.jump.task.summary$taskId))!=1){
        #print(paste("Warning: found multiple Tasks for the jump ID:", jump.no, ", delete the row with 0 real pressure and jumpped to the same stage!"))
        #print(one.jump.task.summary[, c(1:3, 6, 7, 18)])
        for (n.row in 1:nrow(one.jump.task.summary)) {
          if (one.jump.task.summary$realPressure[n.row]==0 && one.jump.task.summary$jumpedTo[n.row]=="SameStage"){
            removed.row.index <- as.numeric(rownames(one.jump.task.summary[n.row, ]))
            one.jump.task.summary <- one.jump.task.summary[-n.row, ]
            rows.to.keep[removed.row.index] <- FALSE
          }
        }
        
        ## rename the task Id in the frame records
        one.jump.frame.records$taskId<-one.jump.task.summary$taskId[1]
      } else if (length(unique(one.jump.task.summary$taskId))==1){
        #print(paste("Warning: found multiple Rows for the jump ID:", jump.no, "delete the row with 0 real pressure and jumpped to the same stage!"))
        #print(one.jump.task.summary[, c(1:3, 6, 7, 18)])
        for (n.row in 1:nrow(one.jump.task.summary)) {
          if (one.jump.task.summary$realPressure[n.row]==0 && one.jump.task.summary$jumpedTo[n.row]=="SameStage"){
            removed.row.index <- as.numeric(rownames(one.jump.task.summary[n.row, ]))
            one.jump.task.summary <- one.jump.task.summary[-n.row, ]
            rows.to.keep[removed.row.index] <- FALSE
          }
        }
        
        ## rename the task Id in the frame records
        one.jump.frame.records$taskId<-one.jump.task.summary$taskId[1]
      }
    } else if (nrow(one.jump.task.summary) < 1){
      print(paste("Warning: no data was found for the jump ID:",  jump.no))
    } 
    
    if (length(table.frame.records.clean)==0){
      table.frame.records.clean <- one.jump.frame.records
    } else {
      table.frame.records.clean <- rbind(table.frame.records.clean, one.jump.frame.records)
    }
  }
  table.task.summary.clean <- table.task.summary[rows.to.keep, ]
  
  ## check where any taskId is missing?
  if (max(table.task.summary.clean$taskId)!=length(unique(table.task.summary.clean$taskId))){
    print(table.task.summary.clean[, c(1:8, 18)])
    ## add the missing taskId in the task summary table
    for (n.task in 1:(nrow(table.task.summary.clean)-1)) {
      if (table.task.summary.clean$taskId[n.task+1]-table.task.summary.clean$taskId[n.task]>1){
        print(paste("Change taskId of row", n.task, "from", table.task.summary.clean$taskId[n.task],  "to", table.task.summary.clean$taskId[n.task-1] +1))
        table.task.summary.clean$taskId[n.task] <- table.task.summary.clean$taskId[n.task+1]-1
      }
    }
    print(table.task.summary.clean[, c(1:8, 18)])
  }
  
  ## check where the order of jump ID, it should be increased one by one
  if (max(table.task.summary.clean$jumpNo)!=length(unique(table.task.summary.clean$jumpNo))){
    for (n.task in 1:(nrow(table.task.summary.clean)-1)) {
      if (table.task.summary.clean$jumpNo[n.task+1]-table.task.summary.clean$jumpNo[n.task]>1){
        print(paste("Change taskId of row", n.task+1, "from", table.task.summary.clean$jumpNo[n.task+1],  "to", table.task.summary.clean$jumpNo[n.task]+1))
        table.task.summary.clean$jumpNo[n.task+1] <- table.task.summary.clean$jumpNo[n.task]+1
      }
    }
  }
  
  table.frame.records.final <- c()
  jump.no.diff <-0
  if (max(table.frame.records.clean$jumpNo)!=length(unique(table.frame.records.clean$jumpNo))){
    for (jump.n in 1:max(table.frame.records.clean$jumpNo)) {
      jump.frames <- subset(table.frame.records.clean, jumpNo==jump.n)
      if (nrow(jump.frames)==0){
        jump.no.diff <- jump.no.diff + 1
      } else {
        jump.frames$jumpNo <- jump.frames$jumpNo -jump.no.diff 
        
        if (length(table.frame.records.final)==0){
          table.frame.records.final <- jump.frames
        } else {
          table.frame.records.final <- rbind(table.frame.records.final, jump.frames)
        }
      }
    }
    print("Warning: reedit jump No in the frame records table:")
  } else {
    table.frame.records.final <- table.frame.records.clean
  }
  
  # the table.frame.records.fixed is more reliable than the table.task.summary.clean
  # because somehow one jump/task is missing in table.task.summary.clean
  # 这里一定使用max，而非统计taskId的频率，因为table.frame.records和table.task.summary.clean中的jumpNo 及taskId 非常不可靠
  jump.no.list <- seq(1, max(table.frame.records.final$jumpNo), 1)
  jump.task.id <- rep(NA, length(jump.no.list))
  jump.direction <- rep(NA, length(jump.no.list))
  jump.ideal.pre <- rep(NA, length(jump.no.list))
  jump.pre.dev <- rep(NA, length(jump.no.list))
  jump.anti.time <-rep(NA, length(jump.no.list))
  jump.exec.time <-rep(NA, length(jump.no.list))
  jump.exec.mean.pressure <-rep(NA, length(jump.no.list))
  jump.exec.max.pressure <-rep(NA, length(jump.no.list))
  jump.exec.min.pressure <-rep(NA, length(jump.no.list))
  jump.ptis.sum <-rep(NA, length(jump.no.list))
  jump.ptis.max <-rep(NA, length(jump.no.list))
  jump.ptis.min <-rep(NA, length(jump.no.list))
  jump.ptis.sd <-rep(NA, length(jump.no.list))
  jump.ptis.mean <-rep(NA, length(jump.no.list))
  jump.pre.grad.sum <- rep(NA, length(jump.no.list))
  jump.pre.grad.max <- rep(NA, length(jump.no.list))
  jump.pre.grad.min <- rep(NA, length(jump.no.list))
  jump.pre.grad.sd <- rep(NA, length(jump.no.list))
  jump.pre.grad.mean<- rep(NA, length(jump.no.list))
  jump.pre.diff.sum <- rep(NA, length(jump.no.list))
  jump.pre.diff.max <- rep(NA, length(jump.no.list))
  jump.pre.diff.min <- rep(NA, length(jump.no.list))
  jump.pre.diff.sd <- rep(NA, length(jump.no.list))
  jump.pre.diff.mean <- rep(NA, length(jump.no.list))
  jump.pre.integrals <- rep(NA, length(jump.no.list))
  library(pracma) # library for integrate
  
  for ( jump.index in 1:length(jump.no.list)) {
    jump.no <- jump.no.list[jump.index]
    one.jump.task.summary <- subset(table.task.summary.clean, jumpNo == jump.no)
    one.jump.frame.records <- subset(table.frame.records.final, jumpNo == jump.no)
    
    if (is.null(one.jump.task.summary) || nrow(one.jump.task.summary) < 1){
      print(paste("no jump data was found in table.task.summary.clean with jump no ", jump.no))
    } else  {
      # get the task id of the jump attempt
      jump.task.id[jump.index] <- one.jump.frame.records$taskId[nrow(one.jump.frame.records)]
      
      # get jump direction
      this.jump.direction <- one.jump.task.summary$direction[1]
      jump.direction[jump.index] <- this.jump.direction
      jump.ideal.pre[jump.index] <-one.jump.task.summary$idealPressure[1]
      
      # get the pressure deviation
      pre.dev <- abs(one.jump.task.summary$idealPressure[1]-one.jump.task.summary$realPressure[1])
      jump.pre.dev[jump.index] <- pre.dev
      
      # get the pressures depending on the jump direction
      if (this.jump.direction == "left"){
        one.jump.frame.records$pressure <- one.jump.frame.records$leftMtkPre
      } else if (this.jump.direction == "right"){
        one.jump.frame.records$pressure <- one.jump.frame.records$rightMtkPre
      } else {
        one.jump.frame.records$pressure <- 0.5* (one.jump.frame.records$rightMtkPre + one.jump.frame.records$leftMtkPre)
      }
      
      jump.pre.integrals[jump.index] <- trapz(one.jump.frame.records$timeStamp, one.jump.frame.records$pressure)
      
      # save the timestamp of a row with the first gockelStatus = "START"
      anti.time <- 0
      exec.time <- 0
      anticipated <- FALSE
      mean.exection.pressure <- 0
      for (row.n in 1:nrow(one.jump.frame.records)) {
        #print(paste("jump no:", jump.no))
        #print(paste(row.n, one.jump.frame.records$timeStamp[row.n]))
        if (one.jump.frame.records$pressure[row.n] >= 0.25 && (!anticipated)){
          anti.time <- one.jump.frame.records$timeStamp[row.n]
          exec.time <- one.jump.frame.records$timeStamp[nrow(one.jump.frame.records)] - anti.time
          #print(paste("anticipation time:", anti.time, "execution time:", exec.time))
          
          execution.pressures <- one.jump.frame.records$pressure[row.n:nrow(one.jump.frame.records)]
          mean.exection.pressure <- mean(execution.pressures)
          max.exection.pressure <- max(execution.pressures)
          min.exection.pressure <- min(execution.pressures)
          #print("execution.pressures: ")
          #print(execution.pressures)
          #print(paste("MEAN:", mean.exection.pressure))
          
          anticipated <- TRUE
        }
      }
      jump.anti.time[jump.index] <- anti.time
      jump.exec.time[jump.index] <- exec.time
      jump.exec.mean.pressure[jump.index] <- mean.exection.pressure
      jump.exec.max.pressure[jump.index] <- max.exection.pressure
      jump.exec.min.pressure[jump.index] <- min.exection.pressure
      
      # calculate the jump.ptis
      pti.sum <- 0
      pti.max <- 0
      pti.min <- 0
      pti.sd <- 0
      pti.mean <- 0
      frame.ptis <- c()
      if (nrow(one.jump.frame.records) > 1){
        for (row.n in 2:nrow(one.jump.frame.records)) {
          p1 <- one.jump.frame.records$pressure[row.n-1]
          p2 <- one.jump.frame.records$pressure[row.n]
          t1 <- one.jump.frame.records$timeStamp[row.n-1]
          t2 <- one.jump.frame.records$timeStamp[row.n]
          if (t2!=t1){
            frame.ptis <- c(frame.ptis, 0.5*(p2+p1)/(abs(t2-t1)))
          }
        }
        pti.sum <- sum(frame.ptis)
        pti.max <- max(frame.ptis)
        pti.min <- min(frame.ptis)
        if (length(frame.ptis)<=1){
          pti.sd <- 0
        } else {
          pti.sd <- sd(frame.ptis)
        }
        pti.mean <- mean(frame.ptis)
      }
      jump.ptis.sum[jump.index] <- pti.sum
      jump.ptis.max[jump.index] <- pti.max
      jump.ptis.min[jump.index] <- pti.min
      jump.ptis.sd[jump.index] <- pti.sd
      jump.ptis.mean[jump.index] <- pti.mean
      
      # calculate the jump pressure gradient
      pre.grad.sum <- 0
      pre.grad.max <- 0
      pre.grad.min <- 0
      pre.grad.sd <- 0
      pre.grad.mean <- 0
      frame.pre.grads <- c()
      if (nrow(one.jump.frame.records) > 1){
        for (row.n in 2:nrow(one.jump.frame.records)) {
          p1 <- one.jump.frame.records$pressure[row.n-1]
          p2 <- one.jump.frame.records$pressure[row.n]
          t1 <- one.jump.frame.records$timeStamp[row.n-1]
          t2 <- one.jump.frame.records$timeStamp[row.n]
          if (t2!=t1){
            frame.pre.grad <- (abs(p2-p1))/(abs(t2-t1))
            frame.pre.grads <- c(frame.pre.grads, frame.pre.grad)
          }
        }
        # record the summe of the pressure gradients
        pre.grad.sum <- sum(frame.pre.grads)
        # record the max. pressure gradients
        pre.grad.max <- max(frame.pre.grads)
        # record the min. pressure gradients
        pre.grad.min <- min(frame.pre.grads)
        if (length(frame.pre.grads)<=1){
          pre.grad.sd <- 0
        } else {
          pre.grad.sd <- sd(frame.pre.grads)
        }
        pre.grad.mean <- mean(frame.pre.grads)
      }
      jump.pre.grad.sum[jump.index] <- pre.grad.sum
      jump.pre.grad.max[jump.index] <- pre.grad.max
      jump.pre.grad.min[jump.index] <- pre.grad.min
      jump.pre.grad.sd[jump.index] <- pre.grad.sd
      jump.pre.grad.mean[jump.index] <- pre.grad.mean
      
      # calculate the jump pressure difference
      pre.diff.sum <- 0
      pre.diff.max <- 0
      pre.diff.min <- 0
      frame.pre.diffs <- abs(diff(one.jump.frame.records$pressure))
      # record the summe of the pressure diffients
      pre.diff.sum <- sum(frame.pre.diffs)
      # record the max. pressure diffients
      pre.diff.max <- max(frame.pre.diffs)
      # record the min. pressure diffients
      pre.diff.min <- min(frame.pre.diffs)
      if (length(frame.pre.diffs)<=1){
        pre.diff.sd <- 0
      } else {
        pre.diff.sd <- sd(frame.pre.diffs)
      }
      pre.diff.mean <- mean(frame.pre.diffs)
      
      jump.pre.diff.sum[jump.index] <- pre.diff.sum
      jump.pre.diff.max[jump.index] <- pre.diff.max
      jump.pre.diff.min[jump.index] <- pre.diff.min
      jump.pre.diff.sd[jump.index] <- pre.diff.sd
      jump.pre.diff.mean[jump.index] <- pre.diff.mean
    }
    
  }
  
  # summarize all paras by the jump NO
  if (length(jump.no.list) != length(jump.task.id) ||
      length(jump.no.list) != length(jump.direction) ||
      length(jump.no.list) != length(jump.pre.dev) ||
      length(jump.no.list) != length(jump.anti.time) ||
      length(jump.no.list) != length(jump.ptis.sum) ||
      length(jump.no.list) != length(jump.pre.grad.sum)){
    print(paste("wrong paras were extracted from dataset "))
    return()
  }
  
  jumps.paras.table <- data.frame(jump.no.list, jump.task.id, jump.direction, jump.ideal.pre, jump.pre.dev, jump.anti.time, jump.exec.time,
                                  jump.exec.mean.pressure, jump.exec.max.pressure, jump.exec.min.pressure,
                                  jump.ptis.sum, jump.ptis.max, jump.ptis.min, jump.ptis.sd, jump.ptis.mean,
                                  jump.pre.grad.sum, jump.pre.grad.max, jump.pre.grad.min, jump.pre.grad.sd, jump.pre.grad.mean,
                                  jump.pre.diff.sum, jump.pre.diff.max, jump.pre.diff.min, jump.pre.diff.sd, jump.pre.diff.mean,
                                  jump.pre.integrals)
  
  ## check NAs
  if (length(jumps.paras.table[is.na(jumps.paras.table)])>0){
    print(paste("Error: NA were generated by extracting game features:"))
    print(jumps.paras.table)
  }
  
  # replace the NA values with their nearest value (above value) or below value using na.locf(jumps.paras.table, fromLast = TRUE)
  #jumps.paras.table.non.na <- na.locf(jumps.paras.table)
  #print("jumps.paras.table.non.na")
  #print(jumps.paras.table.non.na)
  
  # summarize the paras by the taskId
  # 这里一定使用max，而非统计taskId的频率，因为table.frame.records和table.task.summary.clean中的jumpNo 及taskId 非常不可靠
  mission.ids <- seq(1, 16, 1)
  
  feature.table <- data.frame(mission=mission.ids)
  for (index in 1: length(mission.ids) ) {
    task.n <- mission.ids[index]
    #feature.table[index, "mission"] <- task.n
    # select attempts that belong to this task
    task.attempts <- subset(jumps.paras.table, jump.task.id == task.n)
    feature.table[index, "attempts"] <- nrow(task.attempts)
    
    if (nrow(task.attempts)>0){
      feature.table[index, "direction"] <- task.attempts$jump.direction[1]
      feature.table[index, "idealPre"] <- task.attempts$jump.ideal.pre[1]
      
      # deviation to the ideal pressure
      feature.table[index, "preDeviMax"] <- max(task.attempts$jump.pre.dev)
      feature.table[index, "preDeviMin"] <- min(task.attempts$jump.pre.dev)
      feature.table[index, "preDeviMean"] <- mean(task.attempts$jump.pre.dev)
      
      # anticipation time
      feature.table[index, "anticipationTimeMax"] <- max(task.attempts$jump.anti.time)
      feature.table[index, "anticipationTimeMin"] <- min(task.attempts$jump.anti.time)
      feature.table[index, "anticipationTimeMean"] <- mean(task.attempts$jump.anti.time)
      
      # execution time
      feature.table[index, "executionTimeMax"] <- max(task.attempts$jump.exec.time)
      feature.table[index, "executionTimeMin"] <- min(task.attempts$jump.exec.time)
      feature.table[index, "executionTimeMean"] <- mean(task.attempts$jump.exec.time)
      
      # execution phase pressure
      feature.table[index, "executionPreMax"] <- sum(task.attempts$jump.exec.max.pressure)
      feature.table[index, "executionPreMin"] <- sum(task.attempts$jump.exec.min.pressure)
      feature.table[index, "executionPreMean"] <- sum(task.attempts$jump.exec.mean.pressure)
      
      # pti
      feature.table[index, "ptiSum"] <- sum(task.attempts$jump.ptis.sum)
      feature.table[index, "ptiMax"] <- sum(task.attempts$jump.ptis.max)
      feature.table[index, "ptiMin"] <- sum(task.attempts$jump.ptis.min)
      feature.table[index, "ptiSd"] <- sum(task.attempts$jump.ptis.sd)
      feature.table[index, "ptiMean"] <- sum(task.attempts$jump.ptis.mean)
      
      # pressure gradients
      feature.table[index, "preGradSum"] <- sum(task.attempts$jump.pre.grad.sum)
      feature.table[index, "preGradMax"] <- sum(task.attempts$jump.pre.grad.max)
      feature.table[index, "preGradMin"] <- sum(task.attempts$jump.pre.grad.min)
      feature.table[index, "preGradSd"] <- sum(task.attempts$jump.pre.grad.sd)
      feature.table[index, "preGradMean"] <- sum(task.attempts$jump.pre.grad.mean)
      
      # pressure diff
      feature.table[index, "preDiffSum"] <- sum(task.attempts$jump.pre.diff.sum)
      feature.table[index, "preDiffMax"] <- sum(task.attempts$jump.pre.diff.max)
      feature.table[index, "preDiffMin"] <- sum(task.attempts$jump.pre.diff.min)
      feature.table[index, "preDiffSd"] <- sum(task.attempts$jump.pre.diff.sd)
      feature.table[index, "preDiffMean"] <- sum(task.attempts$jump.pre.diff.mean)
      
      # pressure integrals
      feature.table[index, "preIntegrals"] <- sum(task.attempts$jump.pre.integrals)
    } else {
      print(paste("ERROR: no attempts data was found by task", task.n))
    }
  }
  
  # feature.table <- data.frame(mission.ids, attempts.count, task.directions, task.ideal.pre, task.pre.devs, task.anti.times, task.exec.time, task.exec.mean.pressure,
  #                              task.ptis.sum, task.ptis.max, task.ptis.min,
  #                              task.pre.grad.sum, task.pre.grad.max, task.pre.grad.min,
  #                              task.pre.diff.sum, task.pre.diff.max, task.pre.diff.min)
  # names(feature.table) <- c("mission", "attempts", "direction", "idealPre", "preDevi", "anticipationTime", "executionTime", "executionMeanPre",
  #                            "ptiSum", "ptiMax", "ptiMin",
  #                            "preGraSum", "preGraMax", "preGraMin",
  #                            "preDiffSum", "preDiffMax", "preDiffMin")
  
  for (col.n in 1:ncol(feature.table)) {
    if (!is.numeric(feature.table[, col.n])){
      if (is.character(feature.table[, col.n])){
        ## fix the bug by converting the character vector of "direction" to numeric values
        ## convert it firstly to factor at first, then to numeric...
        feature.table[, col.n] <- as.numeric(as.factor (feature.table[, col.n]))
      } else if (is.factor(feature.table[, col.n])){
        feature.table[, col.n] <- as.numeric(feature.table[, col.n])
      } else {
        feature.table[, col.n] <- as.numeric(feature.table[, col.n])
      }
    }
  }
  
  # limit the significant digitals unitively
  is.num <- sapply(feature.table, is.numeric)
  feature.table[is.num] <- lapply(feature.table[is.num], round, 5)
  
  ## check jump directions again
  jump.directions <- c(1, 1, 2, 1, 1, 3, 1, 1, 1, 1, 3, 1, 1, 2, 1, 1)
  if (nrow(feature.table[feature.table$direction!=jump.directions, ])>0){
    print("!!!!!---- Error: jump direction is invalid:")
    print(feature.table[, c(1:8, 18)])
    feature.table$direction <- jump.directions
  } 
  
  ## check NAs
  if (length(feature.table[is.na(feature.table)])>0){
    print(paste("Error: NA were generated by extracting game features:"))
    print(feature.table)
    # replace the NA values with their nearest value (above value) or below value using na.locf(jumps.paras.table, fromLast = TRUE)
    feature.table <-na.locf(feature.table)
  }
  return(feature.table)
}

#### IJ-2: Private function to extract features from the Island-Jump (IJ) game task combinations --####
## Input: 
#- group.features.matrix: a data table with multiple rows including different game feature values
#- task.group.name: name of the task combination, e.g., "TC1"
#- features.names: names of features extracted from each game task, e.g., "smileys",  "collisions", etc.
## Output: 
#- task.group.features.row: a data table with only one row including extracted feature values from different task combinations
get.IJ.game.task.combination.fetures.v1 <- function(group.features.matrix, task.group.name, features.names){
  # print(paste(task.group.name, features.names))
  # print(group.features.matrix)
  
  # names(features.table) <- c("mission", "idealPreLeft", "idealPreRight", "footAreaLeft", "footAreaRight", "executionTime",
  # "anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  #features.names <- c("anticipationTime",  "errorTime", "reactionTime", "preGraLeftMtk", "preGraLeftCal", "preGraRightMtk", "preGraRightCal")
  group.feature.names <- c()
  task.group.features.row <- c()
  for (feature.name in features.names) {
    group.feature.sum.name <- paste(feature.name, "Sum", task.group.name, sep = "")
    group.feature.sum.value <- sum(group.features.matrix[, feature.name])
    
    group.feature.mean.name <- paste(feature.name, "Mean", task.group.name, sep = "")
    group.feature.mean.value <- mean(group.features.matrix[, feature.name])
    
    if (task.group.name=="Right" |task.group.name=="Left" |task.group.name=="MiddlePre" ){
      ## ignored right, left foot and middle pressure groups on 2022-09-17 because sd(one value) generates NA
      group.feature.names <- c(group.feature.names, group.feature.sum.name, group.feature.mean.name)
      group.feature.df <- data.frame(group.feature.sum.value, group.feature.mean.value)
    } else {
      group.feature.sd.name <- paste(feature.name, "Sd", task.group.name, sep = "")
      group.feature.sd.value <- sd(group.features.matrix[, feature.name])
      group.feature.names <- c(group.feature.names, group.feature.sum.name, group.feature.mean.name, group.feature.sd.name)
      group.feature.df <- data.frame(group.feature.sum.value, group.feature.mean.value, group.feature.sd.value)
    }
    
    if (length(task.group.features.row) == 0){
      task.group.features.row <- group.feature.df
    } else {
      task.group.features.row <- cbind(task.group.features.row, group.feature.df)
    }
  }
  names(task.group.features.row) <- group.feature.names
  
  return(task.group.features.row)
}

#### IJ-3: Public/Main function to extract features from the Island-Jump (IJ) game data set --####
## Input: 
#- game.setting.path: the path string where the game setting table was saved
#- task.summary.path: the path string where the task summary table was saved
#- frame.record.path: the path string where the frame record table was saved
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: CPL or CPR
Get.IJ.Game.Fetures.V1 <- function(game.setting.path, task.summary.path, frame.record.path){
  if (!file.exists(game.setting.path)){
    print(paste(game.setting.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(task.summary.path)){
    print(paste(task.summary.path, "  is missing ..."))
    return()
  }
  
  if (!file.exists(frame.record.path)){
    print(paste(frame.record.path, "  is missing ..."))
    return()
  }
  
  table.game.setting <- read.csv(file=game.setting.path, header=TRUE, sep=',')
  table.task.summary <- read.csv(file=task.summary.path, header=TRUE, sep=',')
  table.frame.records <- read.csv(file=frame.record.path, header=TRUE, sep=',')
  
  # reedit the column names
  names(table.game.setting)[1] <- "version"
  names(table.task.summary)[1] <- "jumpNo"
  names(table.frame.records)[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  # deactivate old feature extraction on 23.03.2021
  #features.table <- extract.features.jump.game(table.game.setting, table.task.summary, table.frame.records)
  # # add a feature that summarize the change of the anticipation time
  # acticipation.time.diff.min <- min(abs(diff(features.table$anticipationTime)))
  # acticipation.time.diff.mean <- mean(abs(diff(features.table$anticipationTime)))
  
  # activate new feature extraction involving more pressure-related features on 23.03.2021
  features.matrix <- get.IJ.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  # features extracted by the new function: get.IJ.game.task.fetures.v1()
  group.features.names <- c("attempts",
                            "preDeviMax", "preDeviMin", "preDeviMean",
                            "anticipationTimeMax", "anticipationTimeMin", "anticipationTimeMean",
                            "executionTimeMax", "executionTimeMin", "executionTimeMean",
                            "executionPreMax", "executionPreMin", "executionPreMean",
                            "ptiSum",
                            "ptiMax",
                            "ptiMin",
                            "ptiSd",
                            "ptiMean",
                            "preGradSum",
                            "preGradMax",
                            "preGradMin",
                            "preGradSd",
                            "preGradMean",
                            "preDiffSum",
                            "preDiffMax",
                            "preDiffMin",
                            "preDiffSd",
                            "preDiffMean",
                            "preIntegrals")
  
  
  # task combination 1 of the left foot or both feet
  left.foot.TC1 <- subset(features.matrix, direction ==2|direction ==1)
  # task combination 2 of the left foot or both feet with the low ideal pressure level
  left.foot.TC2 <- subset(left.foot.TC1, idealPre <= 0.7)
  # task combination 3 of the left foot or both feet with the middle ideal pressure level
  left.foot.TC3 <- subset(left.foot.TC1, idealPre> 0.7)
  
  # print("left.foot.TC1")
  # print(left.foot.TC1)
  
  minAntiTimeDiffLeft <- min(abs(diff(left.foot.TC1$anticipationTimeMean)))
  meanAntiTimeDiffLeft <- mean(abs(diff(left.foot.TC1$anticipationTimeMean)))
  group.features.row.left <- data.frame(minAntiTimeDiffLeft, meanAntiTimeDiffLeft)
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  
  features.row.left <- convert.feature.in.row(subset(left.foot.TC1, select= -c(mission, direction, idealPre)))
  names(features.row.left) <- paste("IJL", names(features.row.left),  sep = "")
  names(group.features.row.left) <- paste("IJL", names(group.features.row.left),  sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  
  # task combination 1 of the right foot or both feet
  right.foot.TC1 <- subset(features.matrix, direction ==3|direction ==1)
  # task combination 2 of the right foot or both feet with the low ideal pressure level
  right.foot.TC2 <- subset(right.foot.TC1, idealPre <= 0.7)
  # task combination 3 of the right foot or both feet with the middle ideal pressure level
  right.foot.TC3 <- subset(right.foot.TC1, idealPre> 0.7)
  
  # print("right.foot.TC1")
  # print(right.foot.TC1)
  
  minAntiTimeDiffRight <- min(abs(diff(right.foot.TC1$anticipationTimeMean)))
  meanAntiTimeDiffRight <- mean(abs(diff(right.foot.TC1$anticipationTimeMean)))
  group.features.row.right <- data.frame(minAntiTimeDiffRight, meanAntiTimeDiffRight)
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  
  features.row.right <- convert.feature.in.row(subset(right.foot.TC1, select= -c(mission, direction, idealPre)))
  names(features.row.right) <- paste("IJR", names(features.row.right),  sep = "")
  names(group.features.row.right) <- paste("IJR", names(group.features.row.right),  sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  
  return(cbind(all.features.row.left, all.features.row.right))
}


#### IJ-4: Public/Main function to extract features from the Island-Jump (IJ) game data set --####
## Input: 
#- table.game.setting: the game setting table
#- table.task.summary: the task summary table 
#- table.frame.records: the frame record table 
## Output: 
#- cbind(all.features.row.left, all.features.row.right): a data table row contains all feature values with a indicator of foot side: CPL or CPR
Get.IJ.Game.Fetures.V2 <- function(table.game.setting, table.task.summary, table.frame.records){
  # reedit the column names
  names(table.game.setting)[1] <- "version"
  names(table.task.summary)[1] <- "jumpNo"
  names(table.frame.records)[1] <- "taskId"
  
  # normalize the timestamp
  table.frame.records$timeStamp <- table.frame.records$timeStamp - table.frame.records$timeStamp[1]
  
  # validate the saved table
  if (is.null(table.game.setting) || is.null(table.task.summary)  || is.null(table.frame.records)){
    print("Error, no data to proceed function: public.get.smoothed.pressures ...")
    return()
  }
  
  # deactivate old feature extraction on 23.03.2021
  #features.table <- extract.features.jump.game(table.game.setting, table.task.summary, table.frame.records)
  # # add a feature that summarize the change of the anticipation time
  # acticipation.time.diff.min <- min(abs(diff(features.table$anticipationTime)))
  # acticipation.time.diff.mean <- mean(abs(diff(features.table$anticipationTime)))
  
  # activate new feature extraction involving more pressure-related features on 23.03.2021
  features.matrix <- get.IJ.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
  
  # features extracted by the new function: get.IJ.game.task.fetures.v1()
  group.features.names <- c("attempts",
                            "preDeviMax", "preDeviMin", "preDeviMean",
                            "anticipationTimeMax", "anticipationTimeMin", "anticipationTimeMean",
                            "executionTimeMax", "executionTimeMin", "executionTimeMean",
                            "executionPreMax", "executionPreMin", "executionPreMean",
                            "ptiSum",
                            "ptiMax",
                            "ptiMin",
                            "ptiSd",
                            "ptiMean",
                            "preGradSum",
                            "preGradMax",
                            "preGradMin",
                            "preGradSd",
                            "preGradMean",
                            "preDiffSum",
                            "preDiffMax",
                            "preDiffMin",
                            "preDiffSd",
                            "preDiffMean",
                            "preIntegrals")
  
  
  # task combination 1 of the left foot or both feet
  left.foot.TC1 <- subset(features.matrix, direction ==2|direction ==1)
  # task combination 2 of the left foot or both feet with the low ideal pressure level
  left.foot.TC2 <- subset(left.foot.TC1, idealPre <= 0.7)
  # task combination 3 of the left foot or both feet with the middle ideal pressure level
  left.foot.TC3 <- subset(left.foot.TC1, idealPre> 0.7)
  
  # print("left.foot.TC1")
  # print(left.foot.TC1)
  
  minAntiTimeDiffLeft <- min(abs(diff(left.foot.TC1$anticipationTimeMean)))
  meanAntiTimeDiffLeft <- mean(abs(diff(left.foot.TC1$anticipationTimeMean)))
  group.features.row.left <- data.frame(minAntiTimeDiffLeft, meanAntiTimeDiffLeft)
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC1,  task.group.name = "TC1", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.left <- cbind(group.features.row.left, get.IJ.game.task.combination.fetures.v1( group.features.matrix = left.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  
  features.row.left <- convert.feature.in.row(subset(left.foot.TC1, select= -c(mission, direction, idealPre)))
  names(features.row.left) <- paste("IJL", names(features.row.left),  sep = "")
  names(group.features.row.left) <- paste("IJL", names(group.features.row.left),  sep = "")
  all.features.row.left <- cbind(features.row.left, group.features.row.left)
  
  # task combination 1 of the right foot or both feet
  right.foot.TC1 <- subset(features.matrix, direction ==3|direction ==1)
  # task combination 2 of the right foot or both feet with the low ideal pressure level
  right.foot.TC2 <- subset(right.foot.TC1, idealPre <= 0.7)
  # task combination 3 of the right foot or both feet with the middle ideal pressure level
  right.foot.TC3 <- subset(right.foot.TC1, idealPre> 0.7)
  
  # print("right.foot.TC1")
  # print(right.foot.TC1)
  
  minAntiTimeDiffRight <- min(abs(diff(right.foot.TC1$anticipationTimeMean)))
  meanAntiTimeDiffRight <- mean(abs(diff(right.foot.TC1$anticipationTimeMean)))
  group.features.row.right <- data.frame(minAntiTimeDiffRight, meanAntiTimeDiffRight)
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC1,  task.group.name = "TC1", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC2,  task.group.name = "TC2", features.names = group.features.names))
  group.features.row.right <- cbind(group.features.row.right, get.IJ.game.task.combination.fetures.v1( group.features.matrix = right.foot.TC3,  task.group.name = "TC3", features.names = group.features.names))
  
  features.row.right <- convert.feature.in.row(subset(right.foot.TC1, select= -c(mission, direction, idealPre)))
  names(features.row.right) <- paste("IJR", names(features.row.right),  sep = "")
  names(group.features.row.right) <- paste("IJR", names(group.features.row.right),  sep = "")
  all.features.row.right <- cbind(features.row.right, group.features.row.right)
  
  return(cbind(all.features.row.left, all.features.row.right))
}

# ###### -/-/- Section 6: Test Functions -------------------------------------- ######
# 
# game.data.path <- "C:/local_work_ming/study - gamification/IQ-Game Test Data/Neuro NCS Game Dataset/P105D070922T090822IQGame"
# AC.game.setting.file <- paste(game.data.path, "AFS-Sd.csv", sep = "/")
# AC.task.summary.file <- paste(game.data.path, "AFS-Zf.csv", sep = "/")
# AC.frame.records.file <- paste(game.data.path, "AFS-Ad.csv", sep = "/")
# 
# table.game.setting <- read.csv(file=AC.game.setting.file, header=TRUE, sep=',')
# table.task.summary <- read.csv(file=AC.task.summary.file, header=TRUE, sep=',')
# table.frame.records <- read.csv(file=AC.frame.records.file, header=TRUE, sep=',')
# 
# AC.task.features <- get.AC.game.task.fetures.v1(table.game.setting, table.task.summary, table.frame.records)
# AC.features <- Get.AC.Game.Fetures.V2(table.game.setting, table.task.summary, table.frame.records)
# 
# 
# BFL.game.setting.file <- paste(game.data.path, "BalloonGameSettingLM.csv", sep = "/")
# BFL.task.summary.file <- paste(game.data.path, "BalloonGameTaskSummariesLM.csv", sep = "/")
# BFL.frame.records.file <- paste(game.data.path, "BalloonGameFrameRecordsLM.csv", sep = "/")
# table.game.setting <- read.csv(file=BFL.game.setting.file, header=TRUE, sep=',')
# table.task.summary <- read.csv(file=BFL.task.summary.file, header=TRUE, sep=',')
# table.frame.records <- read.csv(file=BFL.frame.records.file, header=TRUE, sep=',')
# 
# BFL.features <- Get.BF.Game.Fetures.V2("L", table.game.setting, table.task.summary, table.frame.records)
# 
# 
# 
# # BFR.game.setting.file <- paste(game.data.path, "BalloonGameSettingRM.csv", sep = "/")
# # BFR.task.summary.file <- paste(game.data.path, "BalloonGameTaskSummariesRM.csv", sep = "/")
# # BFR.frame.records.file <- paste(game.data.path, "BalloonGameFrameRecordsRM.csv", sep = "/")
# # 
# 
# CP.game.setting.file <- paste(game.data.path, "FBS-Sd.csv", sep = "/")
# CP.task.summary.file <- paste(game.data.path, "FBS-Zf.csv", sep = "/")
# CP.frame.records.file <- paste(game.data.path, "FBS-Ad.csv", sep = "/")
# CP.game.setting <- read.csv(file=CP.game.setting.file, header=TRUE, sep=',')
# CP.task.summary <- read.csv(file=CP.task.summary.file, header=TRUE, sep=',')
# CP.frame.records <- read.csv(file=CP.frame.records.file, header=TRUE, sep=',')
# CP.features <- Get.CP.Game.Fetures.V2(CP.game.setting, CP.task.summary, CP.frame.records)
# 
# 
# IJ.game.setting.file <- paste(game.data.path, "JUMP-Sd.csv", sep = "/")
# IJ.task.summary.file <- paste(game.data.path, "JUMP-Zf.csv", sep = "/")
# IJ.frame.records.file <- paste(game.data.path, "JUMP-Ad.csv", sep = "/")
# table.game.setting <- read.csv(file=IJ.game.setting.file, header=TRUE, sep=',')
# table.task.summary <- read.csv(file=IJ.task.summary.file, header=TRUE, sep=',')
# table.frame.records <- read.csv(file=IJ.frame.records.file, header=TRUE, sep=',')
# 
# IJ.features <- Get.IJ.Game.Fetures.V2(table.game.setting, table.task.summary, table.frame.records)



compare_two_dfs <- function(df1, df2){
  diff.name.cols <- names(df1)[names(df1) != names(df2)]
  if (length(diff.name.cols)>0){
    print(paste("Error: following columns of df1 have different names comparing to df2", diff.name.cols))
  } else {
    result <- all.equal(df1, df2)
    # Print the result
    if (isTRUE(result)) {
      print("The data frames are equal.")
    } else {
      print(paste("The data frames are not equal:", result))
    }
    
    
    # df <- rbind(df1, df2)
    # diff.cols <- c()
    # for (n.col in names(df)) {
    #   if (df[1, n.col]!=df[2, n.col]){
    #     diff.cols <- c(diff.cols, n.col)
    #   }
    # }
    # print(paste("------------", length(diff.cols), "out of", ncol(df), "from df are different: -------------------"))
    # print(df[, diff.cols])
    return(result)
  }
}

# #### compare the features with those extracted by Python code -------------------
# AC.fea.py.path <- "C:/local_work_ming/workspaces/python_workspace/IQGameProject/scripts/output/AC_features_P105D070922T090822.csv"
# AC.fea.df <- read.csv(file=AC.fea.py.path, header=TRUE, sep=',')
# 
# compare_two_dfs(AC.features, AC.fea.df)
# 
# 
# BFL.fea.py.path <- "C:/local_work_ming/workspaces/python_workspace/IQGameProject/scripts/output/BF_features_P105D070922T090822.csv"
# BFL.fea.df <- read.csv(file=BFL.fea.py.path, header=TRUE, sep=',')
# compare_two_dfs(BFL.features, BFL.fea.df)
# 
# 
# CP.fea.py.path <- "C:/local_work_ming/workspaces/python_workspace/IQGameProject/scripts/output/CP_features_P105D070922T090822.csv"
# CP.fea.df <- read.csv(file=CP.fea.py.path, header=TRUE, sep=',')
# compare_two_dfs(CP.features, CP.fea.df)
# 
# 
# ##TODO
# IJ.fea.py.path <- "C:/local_work_ming/workspaces/python_workspace/IQGameProject/scripts/output/IJ_features_P105D070922T090822.csv"
# IJ.fea.df <- read.csv(file=IJ.fea.py.path, header=TRUE, sep=',')
# compare_two_dfs(IJ.features, IJ.fea.df)
