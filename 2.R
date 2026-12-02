library(tidyverse)

input <- read_lines("2-data.txt")

# Part ONe
instruction <- str_split_1(input, "")

# Part Two
instruction <- sort(factor(
    instruction,
    levels = c("r", "v", "b", "g", "y", "o")
))

pattern <- rep(c("r", "o", "y", "g", "b", "v"), 2)

pos <- 1
moves <- 0


instruction |>
    map(\(x) {
        loc <- which(pattern[(pos %% 12) + 1:12] == x)[1]
        pos <<- which(pattern == x)[1]
        moves <<- moves + loc[1]
        # print(paste("pos = ", pos, "letter = ", x, "loc = ", loc[1]))
    })

print(moves)
