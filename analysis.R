# player data
allCasino <- read.csv("all_casino_details2.csv")
# 3 casino profit data
CasinoData <- read.csv("Casino_Gaming_Data.csv")

# ---- data prep and cleaning ----

# Check for duplicate player ids. 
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



# ---- Who are the biggest winners and losers? ----
# and what do they play

splitByPlayer <- function(data) {
  # data.table is much faster than base R for this many rows and players
  dt <- data.table::as.data.table(data)

  # one row per player: number of records and net win/loss
  # (PROFIT is from the player's side, so positive means they won)
  players <- dt[, .(COUNT = .N, CUM_WINLOSS = sum(PROFIT)), by = USER_ID]

  # rows and net win/loss per player per game, sorted so each player's most
  # played game is first (ties go to the game that comes first alphabetically)
  games <- dt[, .(N = .N, WINLOSS = sum(PROFIT)), by = .(USER_ID, GAME_TYPE)]
  data.table::setorder(games, USER_ID, -N, GAME_TYPE)
  mainGames <- unique(games, by = "USER_ID")

  players[mainGames, `:=`(MAIN_GAME = i.GAME_TYPE,
                          MAIN_GAME_COUNT = i.N,
                          MAIN_GAME_WINLOSS = i.WINLOSS),
          on = "USER_ID"]

  # a count and a win/loss column for every game, 0 if never played
  games[, GAME_TYPE := gsub(" ", "_", GAME_TYPE)]
  gameTotals <- data.table::dcast(games, USER_ID ~ GAME_TYPE,
                                  value.var = c("N", "WINLOSS"), fill = 0)
  gameNames <- sort(unique(games$GAME_TYPE))
  oldCols <- c(rbind(paste0("N_", gameNames), paste0("WINLOSS_", gameNames)))
  newCols <- c(rbind(paste0("COUNT_", gameNames),
                     paste0("WINLOSS_", gameNames)))
  data.table::setcolorder(gameTotals, c("USER_ID", oldCols))
  data.table::setnames(gameTotals, oldCols, newCols)

  players <- merge(players, gameTotals, by = "USER_ID", sort = FALSE)

  # biggest winners at the top, biggest losers at the bottom
  data.table::setorder(players, -CUM_WINLOSS)
  as.data.frame(players)
}

playerSummary <- splitByPlayer(allCasino)

# where does most of the money come from and go to

# message("Total amount lost by players (-1 * the casinos winnings)")
sum(playerSummary$CUM_WINLOSS)
# this returns -90100687 which is the casino's profit

winnings <- c()
losses <- c()
for (i in playerSummary$CUM_WINLOSS){
  if (i > 0) {
    winnings <- append(winnings, i)
  }
  if (i < 0) {
    losses <- append(losses, i)
  }
  winnings <- sum(winnings)
  losses <- sum(losses)
}

# Now we are trying to answer the question y% of losers make up x% of losses
# and q% of winners make up w% of winnings

# split players into winners and losers (players who broke even are in neither)
# winners are ordered biggest win first, losers biggest loss first
winningPlayers <- playerSummary[playerSummary$CUM_WINLOSS > 0,
                                c("USER_ID", "CUM_WINLOSS")]

losingPlayers <- playerSummary[playerSummary$CUM_WINLOSS < 0,
                               c("USER_ID", "CUM_WINLOSS")]
losingPlayers <- losingPlayers[order(losingPlayers$CUM_WINLOSS), ]

# number the rows from 1 in both
rownames(winningPlayers) <- NULL
rownames(losingPlayers) <- NULL

total_won <- sum(winningPlayers$CUM_WINLOSS)
running_total <- 0
# filled in by the loop, then added as a column (much faster than
# updating the dataframe on every pass)
cum_winnings <- numeric(nrow(winningPlayers))

for (i in seq_len(nrow(winningPlayers))) {
  running_total <- running_total + winningPlayers$CUM_WINLOSS[i]
  cum_winnings[i] <- running_total
}

winningPlayers$CUM_WINNINGS <- cum_winnings
winningPlayers$CUM_PERCENTAGE <- cum_winnings / total_won * 100

# percentage of all winners from the first row down to this one
winningPlayers$CUM_PLAYER_PERCENTAGE <-
  seq_len(nrow(winningPlayers)) / nrow(winningPlayers) * 100

# same again for the losing players, biggest loss first
total_lost <- sum(losingPlayers$CUM_WINLOSS)
running_total <- 0
cum_losses <- numeric(nrow(losingPlayers))

for (i in seq_len(nrow(losingPlayers))) {
  running_total <- running_total + losingPlayers$CUM_WINLOSS[i]
  cum_losses[i] <- running_total
}

# losses and their total are both negative, so the percentage is positive
losingPlayers$CUM_LOSSES <- cum_losses
losingPlayers$CUM_PERCENTAGE <- cum_losses / total_lost * 100

# percentage of all losers from the first row down to this one
losingPlayers$CUM_PLAYER_PERCENTAGE <-
  seq_len(nrow(losingPlayers)) / nrow(losingPlayers) * 100


# graph

par(mfrow = c(1,2))
plot(winningPlayers$CUM_PLAYER_PERCENTAGE, winningPlayers$CUM_PERCENTAGE, main = "Winning Players")
plot(losingPlayers$CUM_PLAYER_PERCENTAGE, losingPlayers$CUM_PERCENTAGE, main = "losing players")

head(winningPlayers)
head(losingPlayers)

#---- How are all winnings and losses distributed across the casino ----
# histogram of winnings
h <- hist(allCasino$WON,
          breaks = seq(from = 0, to = ceiling(max(allCasino$WON) / 1000) * 1000, by = 1000),
          plot = FALSE)

# log y axis so the rare large wins are visible
# (empty bins are dropped because log(0) can't be plotted)
par(mfrow = c(1, 1))
keep <- h$counts > 0
plot(h$mids[keep], h$counts[keep], type = "h", log = "y",
     main = "Distribution of winnings", xlab = "WON",
     ylab = "Frequency (log scale)")

# histogram of bets
h2 <- hist(allCasino$BET, breaks = seq(from = 0, to = ceiling(max(allCasino$BET)/1000)*1000, by =1000))
par(mfrow = c(1,1))
keep <- h2$counts > 0
plot(h2$mids[keep], h2$counts[keep], type = "h", log = "y",
     main = "Distribution of bets", xlab = "bets", ylab = "Freq (log scale)")

# histogram of profits
h3 <- hist(allCasino$PROFIT,
           breaks = seq(from = floor(min(allCasino$PROFIT) / 100000) * 100000,
                        to = ceiling(max(allCasino$PROFIT) / 100000) * 100000, by = 100000),
           plot = FALSE)
keep <- h3$counts > 0
plot(h3$mids[keep], h3$counts[keep], type = "h", log = "y",
     main = "Distribution of profits", xlab = "PROFIT",
     ylab = "Frequency (log scale)")
