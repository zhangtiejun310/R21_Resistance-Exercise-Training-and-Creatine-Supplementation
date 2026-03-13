# SarQoL scoring script
# Adapted from access script (VBA language) by Nicolas Debortoli (Namur Molecular Tech - nicolas.debortoli@chuuclnamur.uclouvain.be)

#1) Create function for scoring and recording missing elements ----

## DO NOT EDIT THESE LINES!
SarQoL_Score <- function(inputDF, outputDF){
  
  # Initialize variables (equivalent to VBA variables)
  
  ScoreOut <- NULL
  MissElem <- NULL
  outputDF <- NULL
  
  # Loop through each row (equivalent to VBA's recordset loop)
  for (i in 1:nrow(inputDF)) {
    
    # Reset scores for each row
    RunningScore <- 0
    d1scr <- d2scr <- d3scr <- d4scr <- d5scr <- d6scr <- d7scr <- 0
    d1max <- d2max <- d3max <- d4max <- d5max <- d6max <- d7max <- 0
    TotalMax <- 0
    d1els <- 8
    d2els <- 9
    d3els <- 4
    d4els <- 14
    d5els <- 15
    d6els <- 2
    d7els <- 4
    TotalElements <- 56  # Number of questions/part questions requiring an answer
    
    # Q1 - Loop through columns 1 to 6 for domain 1 and domain 3 and domain 4
    for (C in 1:6) {
      if (!is.na(inputDF[i, C])) {
        RunningScore <- RunningScore + inputDF[i, C]
        if (C == 1 || C == 2 || C == 4) {
          d1scr <- d1scr + inputDF[i, C]
          d1max <- d1max + 4
        } else if (C == 3) {
          d3scr <- d3scr + inputDF[i, C]
          d3max <- d3max + 4
        } else if (C == 5 || C == 6) {
          d4scr <- d4scr + inputDF[i, C]
          d4max <- d4max + 4
        }
        TotalMax <- TotalMax + 4
      } else {
        TotalElements <- TotalElements - 1
        if (C == 1 || C == 2 || C == 4) {
          d1els <- d1els - 1
        } else if (C == 3) {
          d3els <- d3els - 1
        } else if (C == 5 || C == 6) {
          d4els <- d4els - 1
        }
      }
    }
    
    # Q2 - Loop through columns 7 for domain 1
    C = 7
    if (!is.na(inputDF[i, C])) {
      RunningScore <- RunningScore + inputDF[i, C]
      d1scr <- d1scr + inputDF[i, C]
      d1max <- d1max + 4
      TotalMax <- TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d1els <- d1els - 1
    }
    
    # Q3 - Loop through columns 8 to 10 for domain 5
    for (C in 8:10) {
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5) {
          RunningScore <- RunningScore + inputDF[i, C]
          d5scr <- d5scr + inputDF[i, C]
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        } else {
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        }
      } else {
        TotalElements <- TotalElements - 1
        d5els <- d5els - 1
      }
    }
    
    # Q4 - Loop through columns 11 to 13 for domain 5
    for (C in 11:13) {
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5) {
          RunningScore <- RunningScore + inputDF[i, C]
          d5scr <- d5scr + inputDF[i, C]
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        } else { # 'I do not undertake these' was ticked, so score = 0 and increase max score
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        }
      } else {
        TotalElements <- TotalElements - 1
        d5els <- d5els - 1
      }
    }
    
    # Q5 - Loop through columns 14 to 16 for domain 5
    for (C in 14:16) {
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5) {
          RunningScore <- RunningScore + inputDF[i, C]
          d5scr <- d5scr + inputDF[i, C]
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        } else { # 'I do not undertake these' was ticked, so score = 0 and increase max score
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        }
      } else {
        TotalElements <- TotalElements - 1
        d5els <- d5els - 1
      }
    }
    
    # Q6 - Loop through columns 17 for domain 1
    C = 17
    if (!is.na(inputDF[i, C])) { # So Q6 answered
      RunningScore <- RunningScore + inputDF[i, C]
      d1scr <- d1scr + inputDF[i, C]
      d1max <- d1max + 4
      TotalMax <- TotalMax + 4
      
      # Q7 - Loop through columns 18 to 25 for domain 1
      if (inputDF[i, C] == 4) { # NO to Q6
        RunningScore <- RunningScore + 2
        d1scr <- d1scr + 2
        d1max <- d1max + 2
        TotalMax <- TotalMax + 2
      } else {
        C = 20
        if (isTRUE(inputDF[i, C] == 1)) { # YES to Q7, 'feel weakness in muscles'
          RunningScore <- RunningScore + 1
          d1scr <- d1scr + 1
          d1max <- d1max + 2
          TotalMax <- TotalMax + 2
        } else {
          for(C in c(18, 19, 21, 22, 23, 24, 25)){
            if (!is.na(inputDF[i, C])) {
              RunningScore <- RunningScore + 2
              d1scr <- d1scr + 2
              d1max <- d1max + 2
              TotalMax <- TotalMax + 2
            }
          }
        }
      }
    } else {
      TotalElements <- TotalElements - 2 # reduce totalelements by 1 for Q6 and 1 (only ) for Q7
      d1els <- d1els - 2
    }
    
    # Q8 - Loop through columns 26 for domain 1
    C = 26
    if (!is.na(inputDF[i, C])) {
      RunningScore <- RunningScore + inputDF[i, C]
      d1scr <- d1scr + inputDF[i, C]
      d1max <- d1max + 4
      TotalMax <- TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d1els <- d1els - 1
    }
    
    
    # Q9 - Loop through columns 27 to 31 for domain 2
    for (C in 27:31) {
      if (!is.na(inputDF[i, C])) {
        RunningScore <- RunningScore + inputDF[i, C]
        d2scr <- d2scr + inputDF[i, C]
        d2max <- d1max + 4
        TotalMax <- TotalMax + 4
      } else {
        TotalElements <- TotalElements - 1
        d2els <- d2els - 1
      }
    }
    
    # Q10 - Loop through columns 32 to 35 for domain 2
    for (C in 32:35) {
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5){
          RunningScore <- RunningScore + inputDF[i, C]
          d2scr <- d2scr + inputDF[i, C]
          d2max <- d2max + 4
          TotalMax <- TotalMax + 4
        } else { # 'I am not walking anymore' was ticked so score=0 and increase max score
          d2max <- d2max + 4
          TotalMax <- TotalMax + 4
        }
      } else {
        TotalElements <- TotalElements - 1
        d2els <- d2els - 1
      }
    }
    
    # Q11 - Loop through columns 36 for domain 4
    C = 36
    if (!is.na(inputDF[i, C])) {
      RunningScore <- RunningScore + inputDF[i, C]
      d4scr <- d4scr + inputDF[i, C]
      d4max <- d4max + 4
      TotalMax <- TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d4els <- d4els - 1
    }
    
    # Q12 - Loop through columns 37 for domain 4
    C = 37
    if (!is.na(inputDF[i, C])) {
      RunningScore <- RunningScore + inputDF[i, C]
      d4scr <- d4scr + inputDF[i, C]
      d4max <- d4max + 4
      TotalMax <- TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d4els <- d4els - 1
    }
    
    # Q13 + Q14 + Q15 - Loop through columns 38 to 46 for domain 3
    # NOTE: if Q13 missing, need to check that is consistent with Q14 and Q15 being missing
    C = 38
    if (!is.na(inputDF[i, C])) {
      RunningScore <- RunningScore + inputDF[i, C]
      d3scr <- d3scr + inputDF[i, C]
      d3max <- d3max + 4
      TotalMax <- TotalMax + 4
      
      if (inputDF[i, C] == 4){ # NO to Q13
        RunningScore <- RunningScore + 2 # add 2 for Q14
        RunningScore <- RunningScore + 2 # add 2 for Q15
        d3scr <- d3scr + 2 # add 2 for Q14
        d3scr <- d3scr + 2 # add 2 for Q15
        d3max <- d3max + 2 # add 2 for Q14
        d3max <- d3max + 2 # add 2 for Q15
        TotalMax <- TotalMax + 2 # add 2 for Q14
        TotalMax <- TotalMax + 2 # add 2 for Q15
      } else { # YES to Q13
        # Q14
        if(inputDF[i, 39] == 1 || inputDF[i, 42] == 1 || !is.na(inputDF[i, C])) { # YES to Q14 'change in weight' or 'loss of mass' ### NOTE NDE: I added !is.na(inputDF[i, C]) not in the original code
          RunningScore <- RunningScore + 1
          d3scr <- d3scr + 1
          d3max <- d3max + 2
          TotalMax <- TotalMax + 2
        } else { # Other answer to Q14
          for (C in 39:45) {
            if (inputDF[i, C] != 39 &&  inputDF[i, C] != 42 && !is.na(inputDF[i, C])){
              RunningScore <- RunningScore + 2
              d3scr <- d3scr + 2
              d3max <- d3max + 2
              TotalMax <- TotalMax + 2
            }
          }
        }
      }
      
      # Q15 degree of upset
      C = 46
      if (C == 1) {
        RunningScore <- RunningScore + 0.5
        d3scr <- d3scr + 0.5
        d3max <- d3max + 2
        TotalMax <- TotalMax + 2
      } else if (C == 2) {
        RunningScore <- RunningScore + 1
        d3scr <- d3scr + 1
        d3max <- d3max + 2
        TotalMax <- TotalMax + 2
      } else if (C == 3) {
        RunningScore <- RunningScore + 1.5
        d3scr <- d3scr + 1.5
        d3max <- d3max + 2
        TotalMax <- TotalMax + 2
      } else {
        RunningScore <- RunningScore + 2
        d3scr <- d3scr + 2
        d3max <- d3max + 2
        TotalMax <- TotalMax + 2
      }
      
    } else {
      TotalElements <- TotalElements - 3 # reduce TotalElements by 1 for Q13, 1 ( only ) for Q14 and 1 for Q15
      d3els <- d3els - 3
    }
    
    # Q16 - Loop through columns 47 for domain 1
    C = 47
    if (!is.na(inputDF[i, C])) {
      #NOTE: only 3 answers instead of 4, so weight them
      if(inputDF[i, C] == 1) {
        RunningScore <- RunningScore + 1.33
        d1scr <- d1scr + 1.33
      } else if (inputDF[i, C] == 1) {
        RunningScore <- RunningScore + 2.66
        d1scr <- d1scr + 2.66
      } else {
        RunningScore <- RunningScore + 3.99
        d1scr <- d1scr + 3.99
      }
      
      d1max <- d1max + 4
      TotalMax <- TotalMax + 4
      
    } else {
      TotalElements <- TotalElements - 1
      d1els <- d1els - 1
    }
    
    # Q17 - Loop through columns 48 to 57 for domain 4 and domain 5
    for (C in 48:57) {
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5) { # if do sport activities
          RunningScore <- RunningScore + inputDF[i, C]
          if (C >= 48 && C <= 55){
            d4scr <- d4scr + inputDF[i, C]
            d4max <- d4max + 4
            TotalMax <- TotalMax + 4
          } else if(C >= 56 && C <= 57) {
            d5scr <- d5scr + inputDF[i, C]
            d5max <- d5max + 4
            TotalMax <- TotalMax + 4
          }
        } else { # 'I do not do this activity was ticked', so increase max score for the question but do not increase running score  (score=0)
          if (C >= 48 && C <= 55){
            d4max <- d4max + 4
            TotalMax <- TotalMax + 4
          } else if(C >= 56 && C <= 57){
            d5max <- d5max + 4
            TotalMax <- TotalMax + 4
          }
        }
      } else {
        TotalElements <- TotalElements - 1
        if (C >= 48 && C <= 55){
          d4els <- d4els - 1
        } else if(C >= 56 && C <= 57){
          d5els <- d5els - 1
        }
      }
    }
    
    for (C in 58:61) { # Public transport, car, shopping, housework
      if (!is.na(inputDF[i, C])) {
        if (inputDF[i, C] != 5) { # do the following (conversely if 5 'I do not do this activity' ticked then score=0 and do not increase max score  - so effectively do nothing)
          RunningScore <- RunningScore + inputDF[i, C]
          d5scr <- d5scr + inputDF[i, C]
          d5max <- d5max + 4
          TotalMax <- TotalMax + 4
        }
      } else {
        TotalElements = TotalElements - 1
        d5els = d5els - 1
      }
    }
    
    # Q18 - Loop through columns 62 for domain 4 and domain 7
    # NOTE: Need to check that if Q18 missing then Q19 is consistent with this
    C = 62
    if (!is.na(inputDF[i, C])) { # Q18 answered
      RunningScore <- RunningScore + inputDF[i, C]
      d4scr <- d4scr + inputDF[i, C]
      d4max <- d4max + 4
      TotalMax <- TotalMax + 4
      
      # Q19
      d7max = d7max + 8
      TotalMax = TotalMax + 8
      
      if (inputDF[i, C] == 4) { # No to Q18
        RunningScore = RunningScore + 8 # Add 8 for Q19
        d7scr = d7scr + 8
      } else { # Yes, to Q18
        for(C in 63:66){
          if (!is.na(inputDF[i, C])) {
            if(inputDF[i, C] == 1) {
              RunningScore <- RunningScore + 1 # NOTE: CAREFUL HERE! Their code seems strange with duplicated chunk. OK SOLVED, duplicate is commented
              d7scr <- d7scr + 1
            } else {
              RunningScore <- RunningScore + 2
              d7scr <- d7scr + 2
            }
          } else {
            RunningScore = RunningScore + 2
            d7scr = d7scr + 2
          }
        }
      }
    } else { # Q18 not answered
      TotalElements <- TotalElements - 5 # if Q18 missing, reduce TotalElements by elements in Q18 & Q19
      d4els = d4els - 1
      d7els = d7els - 4
    }
    
    # Q20 - Loop through columns 67 for domain 4
    C = 67
    if (!is.na(inputDF[i, C])) {
      if (inputDF[i, C] == 1) {
        TotalElements <- TotalElements - 1 # Not sexually active
        d4els <- d4els - 1
      } else if(inputDF[i, C] == 2) {
        RunningScore = RunningScore + 1
        d4scr = d4scr + 1
        d4max = d4max + 4
        TotalMax = TotalMax + 4
      } else if (inputDF[i, C] == 3) {
        RunningScore = RunningScore + 2
        d4scr = d4scr + 2
        d4max = d4max + 4
        TotalMax = TotalMax + 4
      } else if(inputDF[i, C] == 4){
        RunningScore = RunningScore + 3
        d4scr = d4scr + 3
        d4max = d4max + 4
        TotalMax = TotalMax + 4 
      } else if (inputDF[i, C] == 5) {
        RunningScore = RunningScore + 4
        d4scr = d4scr + 4
        d4max = d4max + 4
        TotalMax = TotalMax + 4 
      }
    } else {
      TotalElements <- TotalElements - 1
      d4els <- d4els - 1
    }
    
    # Q21 - Loop through columns 68 for domain 6
    C = 68
    if (!is.na(inputDF[i, C])) {
      if (inputDF[i, C] == 1) {
        RunningScore = RunningScore + 3.99
        d6scr = d6scr + 3.99
      } else if(inputDF[i, C] == 2) {
        RunningScore = RunningScore + 1.33
        d6scr = d6scr + 1.33
      } else if (inputDF[i, C] == 3) {
        RunningScore = RunningScore + 2.66
        d6scr = d6scr + 2.66
      } else if(inputDF[i, C] == 4){
        TotalElements = TotalElements - 1 # Because never participated to sport
        d6els = d6els - 1
      }
      d6max = d6max + 4
      TotalMax = TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d6els <- d6els - 1
    }
    
    # Q22 - Loop through columns 69 for domain 6
    C = 69
    if (!is.na(inputDF[i, C])) {
      if (inputDF[i, C] == 1) {
        RunningScore = RunningScore + 3.99
        d6scr = d6scr + 3.99
      } else if(inputDF[i, C] == 2) {
        RunningScore = RunningScore + 1.33
        d6scr = d6scr + 1.33
      } else if (inputDF[i, C] == 3) {
        RunningScore = RunningScore + 2.66
        d6scr = d6scr + 2.66
      } else if(inputDF[i, C] == 4){
        TotalElements = TotalElements - 1 # Because never participated to sport
        d6els = d6els - 1
      }
      d6max = d6max + 4
      TotalMax = TotalMax + 4
    } else {
      TotalElements <- TotalElements - 1
      d6els <- d6els - 1
    }
    
    # Return score calculations
    
    ScoreOut.tmp <- c(rownames(inputDF)[i], 
                      ifelse(d1max == 0, 0, round(d1scr / d1max * 100, 2)), 
                      ifelse(d2max == 0, 0, round(d2scr / d2max * 100, 2)), 
                      ifelse(d3max == 0, 0, round(d3scr / d3max * 100, 2)),
                      ifelse(d4max == 0, 0, round(d4scr / d4max * 100, 2)), 
                      ifelse(d5max == 0, 0, round(d5scr / d5max * 100, 2)), 
                      ifelse(d6max == 0, 0, round(d6scr / d6max * 100, 2)),
                      ifelse(d7max == 0, 0, round(d7scr / d7max * 100, 2)), 
                      round(RunningScore / TotalMax * 100, 2))
    
    ScoreOut <- rbind(ScoreOut, ScoreOut.tmp)
    
    # Form completion percentage
    
    MissElem.tmp <- c(rownames(inputDF)[i], 
                      ifelse(d1els == 0, 100, round((8 - d1els) / 8 * 100, 1)), 
                      ifelse(d2els == 0, 100, round((9 - d2els) / 9 * 100, 1)), 
                      ifelse(d3els == 0, 100, round((4 - d3els) / 4 * 100, 1)),
                      ifelse(d4els == 0, 100, round((14 - d4els) / 14 * 100, 1)), 
                      ifelse(d5els == 0, 100, round((15 - d5els) / 15 * 100, 1)), 
                      ifelse(d6els == 0, 100, round((2 - d6els) / 2 * 100, 1)),
                      ifelse(d7els == 0, 100, round((4 - d7els) / 4 * 100, 1)), 
                      ifelse(TotalElements == 0, 100, round((56 - TotalElements) / 56 * 100, 1)))
    
    MissElem <- rbind(MissElem, MissElem.tmp)
  }
  
  colnames(ScoreOut) <- c("ID", paste("Score_domain", seq(1, 7), sep = "_"), "Total_score")
  row.names(ScoreOut) <- seq(1:nrow(ScoreOut))
  
  colnames(MissElem) <- c("ID", paste("Missing_domain", seq(1, 7), sep = "_"), "Total_missing")
  row.names(MissElem) <- seq(1:nrow(MissElem))
  
  outputDF <- list(ScoreOut, MissElem)
}

#2) Prepare environment ----

if (!require("pacman"))
  install.packages("pacman")
pacman::p_load(dplyr,
               readxl,
               xlsx)

File.Path <- "C:/Users/path/SARQoL" # Replace by your own path to filled form

# inFile <- list.files(path = File.Path, full.names = TRUE, recursive = FALSE, pattern = "PRE_SarQoL_score.xlsx") # Replace by the name of your file
inFile <- list.files(path = File.Path, full.names = TRUE, recursive = FALSE, pattern = "POST_SarQoL_score.xlsx") # Replace by the name of your file
inFile <- inFile[which(!grepl("\\~\\$", inFile))] # This makes sure to use the correct file if the excel table is opened in parallel

#3) Fetch data from the excel form ----

df <- read_excel(inFile[1], trim_ws = TRUE)
rs <- df[-1, c(-1, -71)]

if(dim(rs)[1] > 1){
  # If the database contains more than one row
  rs <- sapply(rs, as.numeric)
  row.names(rs) <- df$ID[-1]
} else {
  # If the database contains a single row
  rs <- as.data.frame(t(sapply(rs, as.numeric)))
  row.names(rs) <- df$ID[-1]
}

#4) Calculate score and missing elements using the created function ----

res <- SarQoL_Score(rs, res)

#5) Output results

if(dim(rs)[1] > 1){
  # If the database contains more than one row
  OutputDF <- cbind(rs, res[[1]][,-1], res[[2]][,-1])
  colnames(OutputDF)[1:69] <- gsub("^", "Q", colnames(OutputDF)[1:69])
} else {
  # If the database contains a single row
  OutputDF <- as.data.frame(c(rs, res[[1]][,-1], res[[2]][,-1]))
  colnames(OutputDF)[1:69] <- gsub("^X", "Q", colnames(OutputDF)[1:69])
}

View(OutputDF)
# write.csv(OutputDF, "PRE_SarQoL_score_form_full_OUTPUTtest.csv", sep = "")
write.csv(OutputDF, "POST_SarQoL_score_form_full_OUTPUTtest.csv", sep = "")
