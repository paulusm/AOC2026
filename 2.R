library(tidyverse)

input <- read_lines("2-data_test.txt")

instruction <- str_split_1(input,"")

pattern <- c("r","o","y","g","b","v")

pos <- 1

instruction |> map(\(x){
    loc <- which (pattern[pos %% 6 + 1:6] == x)
    if(length(loc) == 0) {
        print("not in bare")
        pos <<- pos + 6 + (6 - pos)
        loc <<- which (pattern[pos %% 6:6] == x)
    } 
    pos <<- pos + loc[1]
    print(pos)
})

print(pos)