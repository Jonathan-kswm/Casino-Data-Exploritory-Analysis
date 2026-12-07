library(moments)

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

# histogram of each player's total p/l, log y axis like the ones above
h4 <- hist(playerSummary$CUM_WINLOSS,
           breaks = seq(from = floor(min(playerSummary$CUM_WINLOSS) / 100000) * 100000,
                        to = ceiling(max(playerSummary$CUM_WINLOSS) / 100000) * 100000, by = 100000),
           plot = FALSE)
keep <- h4$counts > 0

# plot(h4) can't use a log axis, so draw the 100000 wide bars with rect() instead
# bars start at 0.5 rather than 0 (log(0) can't be drawn), so bins with 1 player still show
png("player_pl_hist.png", width = 1920, height = 1080)
plot(NULL, log = "y",
     xlim = range(h4$breaks), ylim = c(0.5, max(h4$counts)),
     main = "Distribution of player p/l", xlab = "CUM_WINLOSS",
     ylab = "Frequency (log scale)")
rect(xleft = head(h4$breaks, -1)[keep], ybottom = 0.5,
     xright = tail(h4$breaks, -1)[keep], ytop = h4$counts[keep],
     col = "grey", border = "black")
dev.off()

# take a step back and look at the mean and variance of things like p/l
mean_total_pl <- mean(playerSummary$CUM_WINLOSS)
var_total_pl <- var(playerSummary$CUM_WINLOSS)

# after looking at distribution of profits maybe pl follows a normal dist

prop_x <- seq(-20000, 20000, length=10000)
prop_y <- dnorm(prop_x, mean = mean_total_pl, sd = sqrt(var_total_pl))

plot(prop_x, prop_y, type = "l", lwd = 2, axes = TRUE, xlab = "", ylab = "")

qqnorm(playerSummary$CUM_WINLOSS)
# after looking at the qq plot for this it may suggest that there are infact heavier tails 
# than a traditional normal distribution

# while players are independent we also have no notion for session length, only 
# session freq

# we can try to check weather our assumption of pl following a normal dist is good
# by carrying out a chi^2 goodness of fit test
# H0: PL follows a normal distribution
# H1: PL does not follow a normal distribution

k <- floor(2*(length(playerSummary$CUM_WINLOSS))^(2/5))
# this will be the number of bins that we split the data into

# bin boundaries c0, c1, ..., ck (k equal width bins from min to max)
# these are set explicitly so the expected values use the same bins as the observed counts
pl_breaks <- seq(min(playerSummary$CUM_WINLOSS), max(playerSummary$CUM_WINLOSS),
                 length.out = k + 1)

split_pl_data <- as.vector(table(cut(playerSummary$CUM_WINLOSS, pl_breaks,
                                     include.lowest = TRUE)))

# expected count in each bin if PL ~ N(xbar, s^2):
# Ei = n[phi((ci - xbar)/s) - phi((ci-1 - xbar)/s)]
E <- function(vect, breaks){
  n <- length(vect)
  xbar <- mean(vect)
  s <- sd(vect)

  # z scores of the bin boundaries
  z <- (breaks - xbar) / s
  # the first and last bins take in the tails, so the probabilities add up to 1
  # and the expected counts add up to n
  z[1] <- -Inf
  z[length(z)] <- Inf

  # pnorm is phi, the standard normal cdf
  # z[-1] are the upper boundaries ci, z[-length(z)] are the lower boundaries ci-1
  n * (pnorm(z[-1]) - pnorm(z[-length(z)]))
}

expected_pl <- E(playerSummary$CUM_WINLOSS, pl_breaks)

# most of the k bins are far out in the tails where the normal expects ~0 players,
# and dividing by an expected count of ~0 gives Inf. the chi^2 approximation also
# needs every Ei >= 5, so neighbouring bins are merged (left to right) until each
# merged bin has an expected count of at least 5
mergeBins <- function(observed, expected, min_expected = 5){
  # group number for each original bin
  group <- integer(length(expected))
  current <- 1
  running_E <- 0
  for (i in seq_along(expected)) {
    group[i] <- current
    running_E <- running_E + expected[i]
    if (running_E >= min_expected) {
      current <- current + 1
      running_E <- 0
    }
  }
  # if the last group ended up below the minimum, join it onto the one before
  if (running_E > 0 && running_E < min_expected) {
    group[group == current] <- current - 1
  }

  list(observed = as.vector(tapply(observed, group, sum)),
       expected = as.vector(tapply(expected, group, sum)))
}

merged_pl <- mergeBins(split_pl_data, expected_pl)

test_statistic <- sum((merged_pl$observed - merged_pl$expected)^2 / merged_pl$expected)

# degrees of freedom: number of bins - 1 - 2 (mean and sd were estimated from the data)
pl_df <- length(merged_pl$expected) - 1 - 2

p_value <- pchisq(test_statistic, df = pl_df, lower.tail = FALSE)

# plot the chi^2 distribution the test statistic is compared against
# x runs from 0 to the 99.9th percentile so the whole curve fits on the plot
alpha <- 0.05
critical_value <- qchisq(1 - alpha, df = pl_df)

x_plot <- seq(0, qchisq(0.999, df = pl_df), length = 1000)
y_plot <- dchisq(x_plot, df = pl_df)

par(mfrow = c(1, 1))
plot(x_plot, y_plot, type = "l", lwd = 2,
     main = paste0("Chi-squared distribution, df = ", pl_df),
     xlab = expression(chi^2), ylab = "Density")

# shade the rejection region (the top 5%)
reject <- x_plot >= critical_value
polygon(c(critical_value, x_plot[reject], max(x_plot)),
        c(0, y_plot[reject], 0),
        col = "tomato", border = NA)
abline(v = critical_value, lty = 2, col = "red")
text(critical_value, max(y_plot) * 0.6, pos = 4, col = "red",
     labels = paste0("critical value = ", round(critical_value, 2)))

# the test statistic is far off the right side of the plot, so point to it
# instead of plotting it at its true position
arrows(max(x_plot) * 0.75, max(y_plot) * 0.3, max(x_plot), max(y_plot) * 0.3,
       length = 0.1, lwd = 2)
text(max(x_plot) * 0.75, max(y_plot) * 0.3, pos = 3,
     labels = paste0("test statistic = ", round(test_statistic), " (off the chart)"))

# from the graph we can clearly see that we can reject H0 at the 5% significance level
# suggesting that we may want to look for a different distribution

# from the qqnorm plot we think that the true distribution of pl
# may have heavier tails than that of the normal distribution

# try the t distribution

# the 5x5 grid is too big for the plot pane, so it is saved to a pdf instead
png("t_qqplots.png", width = 1920, height = 1080)
par(mfrow = c(5, 5))
for (i in 1:25){
  q_theory <- qt(ppoints(length(playerSummary$CUM_WINLOSS)), df = i)

  # pch = "." keeps the pdf small, there are 260k points in each panel
  qqplot(q_theory, playerSummary$CUM_WINLOSS, pch = ".",
         main = paste0("t distribution, df = ", i),
         xlab = "Theoretical t quantiles",
         ylab = "Sample quantiles")

  qqline(playerSummary$CUM_WINLOSS, distribution = function(p) qt(p, df = i),
         col = "red")
}
dev.off()

# looking at that they all look shit like the normal qq plot

# why don't we have a look at the sqew and kurtosis
pl_skew <- skewness(playerSummary$CUM_WINLOSS)
pl_kurtosis <- kurtosis(playerSummary$CUM_WINLOSS)

# from this we get that the distribution of pl is right tailed
# which makes sense as players loose to the house
# and kurtosis is high so it is likely to have extreme outlines

# it is possibly impractical to try and find an exact probability distribution for
# player pl

png("playersum_piars.png", width = 1920, height = 1080)
pairs(playerSummary[, !(names(playerSummary) %in% c("USER_ID", "MAIN_GAME"))])
dev.off()

# that full set of pairs did not necessarily revel anything that interesting
# we can be more selective

# first though we will look at the whole dataset pairs

# store the casino game as a factor, so it has a fixed set of levels
# (and an integer code for each one) that pairs can plot
allCasino$GAME_TYPE <- factor(allCasino$GAME_TYPE)
levels(allCasino$GAME_TYPE)
allCasino$GAME_NAME <- factor(allCasino$GAME_NAME)
levels(allCasino$GAME_NAME)

# we can't easily call pairs on all casino

playerSummary$MAIN_GAME <- factor(playerSummary$MAIN_GAME)

# one colour per game, in the same order as levels(playerSummary$MAIN_GAME)
# (a letter can't be used as the symbol: Slots/Sport and Poker/P2P would match)
colours <- c("red3",         # Aviator
             "blue",         # Exchange
             "black",        # General
             "darkorange",   # Live Casino
             "darkgreen",    # P2P
             "magenta3",     # Poker
             "grey70",       # Slots (pale as it is most of the players)
             "deepskyblue3") # Sport
games <- levels(playerSummary$MAIN_GAME)

# draw the most common games first so the rare ones end up on top
game_sizes <- table(playerSummary$MAIN_GAME)
draw_order <- order(game_sizes[playerSummary$MAIN_GAME], decreasing = TRUE)
plot_data <- playerSummary[draw_order, ]

# most p/l values are near 0 with a few huge ones, so the y axis uses asinh,
# which behaves like a log scale but also works for 0 and negative values
pl_ticks <- c(-1e6, -1e5, -1e4, -1e3, -100, 0, 100, 1e3, 1e4, 1e5, 1e6)

par(mfrow = c(1, 1))
plot(asinh(CUM_WINLOSS / 100) ~ MAIN_GAME_COUNT, data = plot_data,
     col = colours[MAIN_GAME], pch = 16, cex = 0.5,
     ylim = asinh(range(pl_ticks) / 100), yaxt = "n",
     main = "Player p/l against times they played their main game",
     xlab = "MAIN_GAME_COUNT", ylab = "CUM_WINLOSS (asinh scale)")
axis(2, at = asinh(pl_ticks / 100), las = 1, cex.axis = 0.7,
     labels = format(pl_ticks, big.mark = ",", scientific = FALSE, trim = TRUE))
abline(h = 0, lty = 2)
legend("topleft", legend = games, col = colours, pch = 16, ncol = 4,
       title = "Main game", cex = 0.8, bg = "white")


# ---- A better Idea ----

# I think what we need to do is track players over time
# Create plots of game instance (cumulative count as we don't have hours)
# and the cumulative winloss at a given instance.
# Each different game type has its own colour

# if we split by player the main database we could achive this