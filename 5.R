library(tidyverse)
library(gtools)

input <- read_lines("5-data_test.txt")

ops <- input |> str_split_1(" ")

presses <- permutations(length(ops), 3, ops)

doOp <- function(tot, opp) {
   opp <- opp |> str_replace_all("[\\[\\]]", "")
   #oppType <- str_match(opp, "([//*///]?)([0-9]->[0-9]|[0-9]|oct|bksp)")
   ret <- case_when(
      nchar(opp) == 1 ~ ifelse(
         tot == 0,
         as.numeric(opp),
         as.numeric(paste0(as.character(tot), opp))
      ),
      nchar(opp) == 2 ~ floor(eval(parse(
         text = paste0(as.character(tot), opp)
      ))),
      nchar(opp) == 3 ~ baseOf(tot, base = 8),
      nchar(opp) == "bksp" ~ ifelse(
         tot < 10,
         0,
         as.numeric(str_sub(as.character(tot), 1, -2))
      ),
      (nchar(opp) == 4 && opp != "bskp") ~ as.numeric(str_replace_all(
         as.character(tot),
         str_sub(opp, 1, 1),
         str_sub(opp, 4, 1)
      ))
   )
   return(ret)
}

presses |>
   as_tibble() |>
   pmap(\(V1, V2, V3) {
      doOp(0, V1) |> doOp(V2) |> doOp(V3)
   })
