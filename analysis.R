# player data
allCasino <- read.csv("all_casino_details2.csv")
# 3 casino profit data
CasinoData <- read.csv("Casino_Gaming_Data.csv")


# Check for duplicate player ids. If there are any, report the number of unique
# players and return a matrix of player ids and the number of times each played
# (one row of data = one play). Returns NULL if there are no duplicates.
checkDuplicatePlayers <- function(data) {
  ids <- data$USER_ID

  if (anyDuplicated(ids) == 0) {
    message("There are no duplicate player ids.")
    return(invisible(NULL))
  }

  counts <- table(ids)
  message("Duplicate player ids found. Number of unique player ids: ",
          length(counts))

  cbind(USER_ID = as.numeric(names(counts)),
        TIMES_PLAYED = as.vector(counts))
}

playerCounts <- checkDuplicatePlayers(allCasino)


# who is the biggest winner/ looser

