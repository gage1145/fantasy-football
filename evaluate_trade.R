library(dplyr)
library(rlang)



args <- commandArgs(trailingOnly = TRUE)

if (length(args) != 2) stop("Please input 2 players as arguments. ")

your_player <- args[1]
their_player <- args[2]

rankings <- read.csv("rankings.csv") %>%
  select(player_name, VORP)

rank1 <- (
  rankings %>%
    filter(player_name == your_player)
)[["VORP"]]

rank2 <- (
  rankings %>%
    filter(player_name == their_player)
)[["VORP"]]

if (is_empty(rank1)) stop(paste(your_player, "is an invalid argument for your player."))
if (is_empty(rank2)) stop(paste(their_player, "is an invalid argument for their player."))

print(
  ifelse(
    rank1 > rank2,
    "Trade is not prefereable.",
    "Trade is preferable."
  )
)
print(paste("Difference in VORP:", round(rank2 - rank1, 3)))
