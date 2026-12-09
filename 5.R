library(tidyverse)
library(gtools)

input <- read_lines("5-data_test.txt")

ops <- input |> str_split_1(" ")

#pt1 presses <- permutations(length(ops), 3, ops, repeats.allowed=T)

presses <- permutations(length(ops), length(ops), ops, repeats.allowed=T)

doOp <- function(tot, oppRaw) {
   opp <- oppRaw |> str_replace_all("[\\[\\]]", "")
   #oppType <- str_match(opp, "([//*///]?)([0-9]->[0-9]|[0-9]|oct|bksp)")
   if(nchar(opp) == 1){
      return(ifelse(tot == 0,
         as.numeric(opp),
         as.numeric(paste0(as.character(tot), opp))
      ))
    }
    if(nchar(opp) == 2){
        return(floor(eval(parse(
         text = paste0(as.character(tot), opp)
      ))))
    }
    if(nchar(opp) == 3){
        return(as.numeric(paste0(baseOf(tot, base = 8), collapse="")))
    }
    if(opp == "bksp"){
        return(ifelse(
         tot < 10,
         0,
         as.numeric(str_sub(as.character(tot), 1, -2))
        ))
    }
    if (nchar(opp) == 4 & opp != "bskp"){
        return(
        as.numeric(str_replace_all(
         as.character(tot),
         str_sub(opp, 1, 1),
         str_sub(opp, 4, 4)
      )))
    }
    return -1
}

presses |>
   as_tibble() |>
   pmap(\(V1, V2, V3) {
      doOp(0, V1) |> doOp(V2) |> doOp(V3)
   }) |> unique() |> reduce(sum)


